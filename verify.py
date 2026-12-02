import argparse
import hashlib
import json
import math
from pathlib import Path

from PIL import Image, ImageChops, ImageDraw, ImageFont

STATES = {
    "untouched": ([], []),
    "one-touch": (["level"], [1]),
    "adjusted": (["level"], [1]),
    "two-touches": (["level", "tint"], [1, 2]),
    "release-one": (["tint"], [2]),
    "released": ([], []),
    "held-again": (["level", "tint"], [1, 2]),
    "disabled": (["level", "tint"], []),
    "disabled-released": ([], []),
    "reenabled": ([], []),
    "rig": (["level"], []),
}
DEVICE = {"level": "encoder-2", "tint": "encoder-3"}
NO_OVERLAY = {"disabled", "disabled-released", "rig"}
CANVAS = [0, 0, 960, 160]
FONT = Path("/usr/share/fonts/truetype/dejavu")


def validate(directory, baseline):
    result = json.loads((directory / "receipt.json").read_text())
    rows = {row["name"]: row for row in result["states"]}
    assert list(rows) == list(STATES), rows.keys()
    transfers = result["transfers"]
    assert transfers["header"] == transfers["payload"] >= len(rows), transfers
    assert transfers["opens"] == transfers["closes"] == 1, transfers
    assert transfers["bytes"] == transfers["payload"] * (327680 + 16), transfers

    previous = None
    images = {}
    for state, row in rows.items():
        raw, touched = STATES[state]
        browser, view = row["browser"], row["view"]
        dom, scene = browser["dom"], view["scene"]
        strip, room = dom["strip"], dom["room"]
        projected = room["scene"]
        assert row["raw-touches"] == raw and row["device-touches"] == [DEVICE[id] for id in raw], row
        assert row["id"] == browser["id"], (state, row["id"], browser["id"])
        assert 0 < browser["bytes"] <= 65536, (state, browser["bytes"])
        assert browser["errors"] == [] and "/studio/preview.js" in browser["requests"], (state, browser)
        assert dom["viewport"] == [960, 160, 1], (state, dom)
        assert dom["canvas"] == dom["body"] == dom["surface"] == CANVAS, (state, dom)
        assert dom["drawingBuffer"] == [960, 160] and dom["status"] == "", (state, dom)
        assert dom["caption"]["box"][1] >= 130 and "8 / 8 fixtures" in dom["caption"]["text"], (state, dom["caption"])
        assert room["retainedCanvas"] and room["ready"] and not room["contextLost"], (state, room)
        assert room["lightCount"] > 0 and room["lighting"] == "hold", (state, room)
        assert "SwiftShader" in room["device"], (state, room["device"])
        expected_level = 0.7 if state in {"untouched", "one-touch"} else 0.8
        assert len(projected["emitted"]) == scene["fixture-count"], (state, projected["emitted"])
        assert all(math.isclose(fixture["color"][0], expected_level) for fixture in projected["emitted"]), (state, projected["emitted"])
        assert room["mode"] == view["display-mode"] == ("rig" if state == "rig" else "simulator"), (state, room, view)
        assert room["camera"] == scene["camera"] == "fit", (state, room, scene)
        expected = {key: scene[source] for key, source in dict(runtime="runtime-id", epoch="epoch",
                    revision="revision", frame="frame-number", time="time-ms", show="show-id", count="fixture-count").items()}
        assert {k: v for k, v in projected.items() if k != "emitted"} == expected, (state, projected, expected)
        assert row["capture-ns"] < row["completed-ns"], (state, row)
        if previous:
            prev_scene = previous["view"]["scene"]
            assert scene["runtime-id"] == prev_scene["runtime-id"] and scene["epoch"] == prev_scene["epoch"], state
            assert scene["frame-number"] > prev_scene["frame-number"], state
            assert scene["time-ms"] > prev_scene["time-ms"] and scene["revision"] >= prev_scene["revision"], state
            assert room["draws"] > previous["browser"]["dom"]["room"]["draws"], state
        previous = row

        if baseline or state in NO_OVERLAY:
            assert strip is None and not view.get("room-parameter-overlay?"), (state, strip, view)
            assert view["touches"] == [] and view["parameters"] == [], (state, view)
        else:
            assert view["room-parameter-overlay?"] is True, (state, view)
            assert view["touches"] == raw and view["instance-id"] == result["instance-id"], (state, view)
            assert [parameter["param"] for parameter in view["parameters"]] == ["period", "level", "tint"], (state, view)
            assert strip and strip["name"] == "Cue parameter overlay", (state, strip)
            assert strip["box"] == [0, 0, 960, 59 if touched else 34], (state, strip)
            slots = strip["children"]
            assert len(slots) == 8 and [slot["index"] for slot in slots if slot["touched"]] == touched, (state, slots)
            for i, slot in enumerate(slots):
                assert slot["index"] == i and slot["box"] == [i * 120, 0, 120, 59 if i in touched else 34], (state, slot)
            assert [slot["label"] for slot in slots[:3]] == ["Period", "Level", "Tint"], (state, slots)
            assert slots[0]["value"] == "3/4", (state, slots)
            assert slots[2]["component"] == "hue" and slots[2]["value"] == "0.056", (state, slots)
            assert all(slot["label"] is None for slot in slots[3:]), (state, slots)

        png = directory / row["png"]
        data = png.read_bytes()
        assert len(data) == row["png-bytes"], (state, len(data), row["png-bytes"])
        assert hashlib.sha256(data).hexdigest() == row["sha256"], state
        with Image.open(png) as raw:
            assert raw.size == (960, 160) and raw.format == "PNG", (state, png)
            images[state] = raw.convert("RGB")
        lower_room = images[state].crop((0, 65, 960, 137))
        assert len(lower_room.getcolors(960*72)) > 96, (state, "visible room appears empty")

    if not baseline:
        def value(state):
            return rows[state]["browser"]["dom"]["strip"]["children"][1]["value"]
        assert float(value("adjusted")) > float(value("one-touch")), (value("adjusted"), value("one-touch"))
        assert value("adjusted") == value("two-touches") == value("release-one") == value("released") == value("reenabled")
        for a, b in [("untouched", "one-touch"), ("adjusted", "two-touches"),
                     ("two-touches", "release-one"), ("release-one", "released"),
                     ("held-again", "disabled"), ("disabled-released", "reenabled")]:
            assert ImageChops.difference(images[a].crop((0, 0, 360, 59)),
                                        images[b].crop((0, 0, 360, 59))).getbbox(), (a, b)
    print(result["product"], "passed", len(rows), "completed scene captures", transfers)
    return result, rows, images


def media(directory, baseline, final, baseline_images, final_images, multiple_png):
    directory.mkdir(exist_ok=True, parents=True)
    (directory / "push3-room-overlay.png").write_bytes(multiple_png.read_bytes())
    headline = ImageFont.truetype(str(FONT / "DejaVuSans-Bold.ttf"), 18)
    detail = ImageFont.truetype(str(FONT / "DejaVuSans.ttf"), 15)
    screens = [
        ("Before", "Level and Tint held", baseline, baseline_images["two-touches"]),
        ("Room preview", "No encoder touched", final, final_images["untouched"]),
        ("Level", "Encoder 2 touched", final, final_images["one-touch"]),
        ("Level adjusted", "Encoder 2 turned while held", final, final_images["adjusted"]),
        ("Level and Tint", "Encoders 2 and 3 touched", final, final_images["two-touches"]),
        ("Tint remains", "Encoder 2 released", final, final_images["release-one"]),
        ("Room preview", "Both encoders released", final, final_images["released"]),
        ("Overlay disabled", "Encoders 2 and 3 held", final, final_images["disabled"]),
    ]
    frames = []
    for title, subtitle, sha, screenshot in screens:
        slide = Image.new("RGB", (960, 210), "#111715")
        draw = ImageDraw.Draw(slide)
        draw.text((15, 11), title, font=headline, fill="#ecf1e7")
        draw.text((15 + draw.textlength(title, font=headline) + 18, 14), subtitle, font=detail, fill="#b9c9b9")
        draw.text((943, 13), sha[:8], anchor="rt", font=detail, fill="#b9c9b9")
        draw.line((0, 43, 960, 43), fill="#344238")
        slide.paste(screenshot, (0, 44))
        frames.append(slide.quantize(colors=256, method=Image.Quantize.MEDIANCUT, dither=Image.Dither.FLOYDSTEINBERG))
    gif = directory / "push3-room-overlay.gif"
    frames[0].save(gif, save_all=True, append_images=frames[1:], loop=0, duration=[2000]*7+[2500],
                   disposal=2, optimize=False)
    with Image.open(gif) as animation:
        assert animation.n_frames == len(screens) and animation.size == (960, 210)
    print("Wrote", gif, gif.stat().st_size, "bytes")


if __name__ == "__main__":
    parser = argparse.ArgumentParser()
    parser.add_argument("baseline", type=Path)
    parser.add_argument("final", type=Path, nargs="?")
    parser.add_argument("--review", type=Path)
    args = parser.parse_args()
    base_result, _, base_images = validate(args.baseline, True)
    if args.final:
        final_result, rows, final_images = validate(args.final, False)
        if args.review:
            media(args.review, base_result["product"], final_result["product"], base_images, final_images,
                  args.final / rows["two-touches"]["png"])
