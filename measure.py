#!/usr/bin/env python3
import argparse
import base64
from functools import partial
import gzip
import hashlib
from http.server import SimpleHTTPRequestHandler, ThreadingHTTPServer
from io import BytesIO
import json
from pathlib import Path
from threading import Thread
from urllib.parse import urlencode

from PIL import Image
from playwright.sync_api import sync_playwright


def sha(data):
    return hashlib.sha256(data).hexdigest()


def encode(obj):
    return json.dumps(obj, ensure_ascii=False, separators=(",", ":")).encode("utf-8")


def main():
    parser = argparse.ArgumentParser()
    parser.add_argument("www", type=Path)
    parser.add_argument("output", type=Path)
    parser.add_argument("--pairs", type=int, default=3)
    parser.add_argument("--chromium", default="/usr/bin/chromium")
    args = parser.parse_args()
    args.output.mkdir(parents=True, exist_ok=True)
    payloads = {}

    class Handler(SimpleHTTPRequestHandler):
        def do_GET(self):
            if self.path.startswith("/plan/"):
                data = payloads.get(self.path.removeprefix("/plan/"))
                if data is None:
                    self.send_error(404)
                    return
                self.send_response(200)
                self.send_header("Content-Type", "application/json")
                self.send_header("Content-Encoding", "gzip")
                self.send_header("Content-Length", str(len(data)))
                self.end_headers()
                self.wfile.write(data)
                return
            super().do_GET()

        def log_message(self, *_):
            pass

    server = ThreadingHTTPServer(("127.0.0.1", 0), partial(Handler, directory=args.www))
    thread = Thread(target=server.serve_forever, daemon=True)
    thread.start()
    origin = f"http://127.0.0.1:{server.server_port}"
    flags = ["--use-gl=angle", "--use-angle=swiftshader",
             "--enable-unsafe-swiftshader", "--disable-gpu-shader-disk-cache"]
    fixed_show = sha((args.www / "show.json").read_bytes())
    receipt = {"identity": json.loads((args.www / "identity.json").read_text()),
               "showProjectionSha256": fixed_show, "flags": flags, "samples": {}}

    def write_receipt():
        (args.output / "raw.json").write_text(json.dumps(receipt, indent=2) + "\n")

    def read_image(sample, name=None):
        image = base64.b64decode(sample["observed"].pop("png").split(",", 1)[1])
        with Image.open(BytesIO(image)) as box:
            pixels = box.convert("RGB")
            if any(lo == hi for lo, hi in pixels.getextrema()):
                raise AssertionError("Accepted canvas was blank or flat")
            sample["pixelSha256"] = sha(pixels.tobytes())
            sample["size"] = pixels.size
            if name:
                (args.output / (name + ".png")).write_bytes(image)
        assert sample["digest"] == fixed_show
        assert sample["observed"]["show"] == "room-550-saved"
        return sample

    def browser_sample(playwright, name, mode="baseline", retained=False, cue=False,
                       plan=None, expected=None, quality=None, shape=None, images=False):
        parameters = {k: v for k, v in {"mode": mode, "plan": plan, "expected": expected,
                                         "quality": quality, "shape": shape}.items() if v is not None}
        browser = playwright.chromium.launch(executable_path=args.chromium, args=flags)
        receipt["chromium"] = browser.version
        try:
            page = browser.new_page(viewport={"width": 560, "height": 330}, reduced_motion="reduce")
            errors = []
            page.on("pageerror", lambda error: errors.append(str(error)))
            page.goto(origin + "/?" + urlencode(parameters), wait_until="domcontentloaded")
            page.wait_for_function("Boolean(window.roomStartup)", timeout=30_000)
            if retained:
                initial = read_image(page.evaluate("roomStartup.show(1, {cold:true})"))
                assert initial["observed"]["epoch"] == 1 and initial["observed"]["frame"] == 1
                settled = page.evaluate("roomStartup.settle()")
            frame = read_image(page.evaluate("(retained) => roomStartup.show(2, {cold:!retained})", retained),
                               name if images else None)
            assert frame["observed"]["epoch"] == 2 and frame["observed"]["frame"] == 2
            captured = frame["probe"].pop("plan") if frame["probe"] else None
            if retained:
                frame.update(initial=initial, settled=settled)
            if cue:
                frame["cue"] = read_image(page.evaluate("roomStartup.show(2, {cue:true})"),
                                          name + "-cue" if images else None)
                assert frame["cue"]["observed"]["frame"] == 3
                assert frame["cue"]["pixelSha256"] != frame["pixelSha256"]
            assert not errors, errors
            page.evaluate("roomStartup.close()")
            receipt["samples"][name] = frame
            write_receipt()
            print(name, round(frame["observed"]["ms"]), "ms", stages(frame), flush=True)
            return frame, captured
        finally:
            browser.close()

    def stages(sample):
        rows = sample["probe"]["report"]["stages"] if sample["probe"] else []
        return sum(row["hit"] for row in rows), len(rows)

    try:
        with sync_playwright() as playwright:
            _, plan = browser_sample(playwright, "capture", "capture")
            body = encode(plan)
            valid_digest = sha(body)
            payloads["valid"] = gzip.compress(body, mtime=0)
            invalid_json = b'{"schema":'
            malformed = encode(plan | {"entries": [[42, None]]})
            stale = encode(plan | {"build": "another-build"})
            plan["entries"][0][1][0]["fragmentGlsl"] += "\nint extra;"
            altered = encode(plan)
            for name, content in [("invalid-json", invalid_json), ("malformed", malformed),
                                  ("stale", stale), ("altered", altered)]:
                payloads[name] = gzip.compress(content, mtime=0)
            receipt["plan"] = {"bytes": len(body), "gzipBytes": len(payloads["valid"]),
                               "sha256": valid_digest}
            for index in range(args.pairs):
                settings = [
                    ("fresh", {}),
                    ("saved", {"plan": "valid", "expected": valid_digest}),
                    ("retained", {"retained": True})
                ]
                for mode, options in settings[index % 3:] + settings[:index % 3]:
                    browser_sample(playwright, f"{mode}-{index+1}",
                                   cue=index == 0 and mode != "saved", images=index == 0, **options)
            browser_sample(playwright, "release", mode="release")
            for name, digest in [("invalid-json", sha(invalid_json)), ("malformed", sha(malformed)),
                                 ("stale", sha(stale)), ("altered", valid_digest), ("missing", valid_digest)]:
                control, _ = browser_sample(playwright, name, plan=name, expected=digest)
                assert stages(control)[0] == 0 and control["probe"]["report"]["planStatus"] == "miss"
            samples = receipt["samples"]
            equal = [sample for name, sample in samples.items() if not name.startswith("changed")]
            assert len({sample["pixelSha256"] for sample in equal}) == 1
            for index in range(1, args.pairs + 1):
                fresh, saved, retained = (samples[f"{mode}-{index}"] for mode in ("fresh", "saved", "retained"))
                assert stages(fresh)[0] == 0 and stages(saved)[0] == stages(saved)[1] == stages(fresh)[1]
                assert stages(retained)[1] == retained["settled"]["stageCount"]
                assert retained["telemetry"]["programCount"] == retained["settled"]["programCount"]
            for key, value in [("quality", "mobile"), ("shape", "changed")]:
                base, _ = browser_sample(playwright, f"changed-{key}", **{key: value})
                reused, _ = browser_sample(playwright, f"changed-{key}-saved", plan="valid", expected=valid_digest,
                                           **{key: value})
                assert base["pixelSha256"] == reused["pixelSha256"]
                hits, total = stages(reused)
                assert hits < total
            receipt["qualified"] = True
            write_receipt()
    finally:
        server.shutdown()
        thread.join()
        server.server_close()


if __name__ == "__main__":
    main()
