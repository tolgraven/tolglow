import hashlib
import json
import math
from pathlib import Path

from PIL import Image, ImageDraw, ImageFont

ROOT = Path("/tmp/tol530-cross-cue-replay")
SIZE = [0, 0, 960, 160]
SCENES = {
    "merlot-selected": ("merlot", 0.6, 0.4, None),
    "merlot-held": ("merlot", 0.6, 0.4, "merlot"),
    "ember-selected-while-held": ("ember", 0.6, 0.4, "merlot"),
    "held-detent": ("ember", 0.61, 0.4, "merlot"),
    "released": ("ember", 0.61, 0.4, None),
    "ember-retouched": ("ember", 0.61, 0.4, "ember"),
    "retouched-detent": ("ember", 0.61, 0.41, "ember"),
    "finished": ("ember", 0.61, 0.41, None),
}
FONT = Path("/usr/share/fonts/truetype/dejavu")
TITLE = ImageFont.truetype(str(FONT / "DejaVuSans-Bold.ttf"), 18)
DETAIL = ImageFont.truetype(str(FONT / "DejaVuSans.ttf"), 15)


def verify(path, expect_fixed):
    receipt = json.loads((path / "receipt.json").read_text())
    rows = {record["name"]: record for record in receipt["states"]}
    assert list(rows) == list(SCENES), rows.keys()
    assert rows["merlot-held"]["midi"] == [[0x90, 0x08, 0x7F]]
    assert rows["ember-selected-while-held"]["midi"] == [[0x90, 0x24, 0x7F]]
    assert rows["held-detent"]["midi"] == [[0xB0, 0x4F, 0x01]]
    ids = receipt["instances"]
    assert ids["ember"] != ids["merlot"], ids
    transfers = receipt["transfers"]
    assert transfers["header"] == transfers["payload"] >= len(rows), transfers
    assert transfers["opens"] == transfers["closes"] == 1, transfers
    assert transfers["bytes"] == transfers["payload"] * (327680 + 16), transfers

    prev_frame = prev_draw = prev_epoch = None
    images = {}
    for name, row in rows.items():
        selected, merlot_level, ember_level, gesture = SCENES[name]
        expected_target = ids[gesture if expect_fixed else selected] if gesture else None
        expected_touches = [{"param": "level", "component": 0, "instance-id": expected_target}] if gesture else []
        expected_expanded = expected_target == ids[selected]
        assert row["selected"] == selected, row
        assert row["raw-selected"] == row["view"]["instance-id"] == row["device"]["selected"] == ids[selected], row
        assert row["raw-targets"] == row["view"]["targets"] == expected_touches, (name, row["raw-targets"])
        assert row["device"]["errors"] == [], (name, row["device"]["errors"])
        assert row["device"]["controls"] == (["master"] if gesture else []), (name, row["device"])
        assert row["device"]["gesture"] == (
            {"instance-id": ids[gesture], "param": "level", "encoder": "master"} if gesture else {}
        ), (name, row["device"]["gesture"])
        for cue, value in [("ember", ember_level), ("merlot", merlot_level)]:
            instance = row["cues"][cue]
            assert instance["instance-id"] == ids[cue], (name, instance)
            assert instance["phase"] == "running" and math.isclose(value, instance["value"]), (name, instance)
        browser, view = row["browser"], row["view"]
        assert browser["id"] == row["id"] and 0 < browser["bytes"] <= 65536, row
        assert "/studio/preview.js" in browser["requests"] and browser["errors"] == [], browser
        assert view["overlay?"] is True and view["mode"] == "simulator", view
        dom = browser["dom"]
        assert dom["viewport"] == [960, 160, 1], dom
        assert dom["canvas"] == dom["body"] == dom["surface"] == SIZE, dom
        assert dom["drawingBuffer"] == [960, 160] and dom["status"] == "", dom
        assert dom["caption"]["box"][1] >= 130 and "8 / 8 fixtures" in dom["caption"]["text"], dom
        room = dom["room"]
        assert room["retainedCanvas"] and room["ready"] and not room["contextLost"], room
        assert room["lightCount"] > 0 and room["lighting"] == "hold" and "SwiftShader" in room["device"], room
        scene = view["scene"]
        keys = {"runtime": "runtime-id", "epoch": "epoch", "revision": "revision",
                "frame": "frame-number", "time": "time-ms", "show": "show-id", "count": "fixture-count"}
        assert {k: room["scene"][k] for k in keys} == {k: scene[v] for k, v in keys.items()}, (name, scene, room)
        emitted = room["scene"]["emitted"]
        assert len(emitted) == 8, (name, emitted)
        assert all(math.isclose(e["color"][0], ember_level) for e in emitted[:4]), (name, emitted)
        assert all(math.isclose(e["color"][0], merlot_level * 0.65) for e in emitted[4:]), (name, emitted)
        assert row["capture-ns"] < row["completed-ns"], row
        if prev_frame is not None:
            assert scene["epoch"] == prev_epoch and scene["frame-number"] > prev_frame and room["draws"] > prev_draw, scene
        prev_frame, prev_draw, prev_epoch = scene["frame-number"], room["draws"], scene["epoch"]
        strip = dom["strip"]
        assert strip["name"] == "Cue parameter overlay", strip
        height = 59 if expected_expanded else 34
        assert strip["box"] == [0, 0, 960, height], strip
        slots = strip["children"]
        assert len(slots) == 8 and slots[0]["touched"] == expected_expanded, slots
        assert all(slot["index"] == i and slot["box"] == [120 * i, 0, 120, height if i == 0 else 34]
                   for i, slot in enumerate(slots)), slots
        assert slots[0]["label"] == f"{selected.title()} Level", slots[0]
        expected_level = ember_level if selected == "ember" else merlot_level
        assert math.isclose(float(slots[0]["value"]), expected_level), slots[0]
        assert [p["param"] for p in view["parameters"]] == ["level"], view
        assert math.isclose(view["parameters"][0]["effective-value"], expected_level), view

        file = path / row["png"]
        raw = file.read_bytes()
        assert len(raw) == row["png-bytes"] and hashlib.sha256(raw).hexdigest() == row["sha256"], file
        with Image.open(file) as frame:
            assert frame.size == (960, 160) and frame.format == "PNG", file
            images[name] = frame.convert("RGB")
    print(receipt["product"], receipt["afterglow"], "passed", len(rows), "completed captures", transfers)
    return receipt, images


def slide(title, explanation, sha, screenshot):
    output = Image.new("RGB", (960, 204), "#111715")
    draw = ImageDraw.Draw(output)
    draw.text((15, 11), title, font=TITLE, fill="#ecf1e7")
    draw.text((15 + draw.textlength(title, font=TITLE) + 18, 14), explanation, font=DETAIL, fill="#b9c9b9")
    draw.text((943, 13), sha[:8], anchor="rt", font=DETAIL, fill="#b9c9b9")
    draw.line((0, 43, 960, 43), fill="#344238")
    output.paste(screenshot, (0, 44))
    return output


def media(old, fixed, old_images, fixed_images):
    before_sha, after_sha = old["afterglow"], fixed["afterglow"]
    before = ("Before", "Merlot 0.60 → 0.61. Ember 0.40 is highlighted.", before_sha, old_images["held-detent"])
    after = ("After", "Merlot 0.60 → 0.61. Ember 0.40 stays compact.", after_sha, fixed_images["held-detent"])
    slides = [
        ("Merlot selected", "Touch starts the Merlot Level gesture", after_sha, fixed_images["merlot-held"]),
        ("Switch to Ember", "Keep holding the encoder", before_sha, old_images["ember-selected-while-held"]),
        before,
        ("Switch to Ember", "The held gesture stays on Merlot", after_sha, fixed_images["ember-selected-while-held"]),
        after,
        ("Release", "Merlot 0.60 → 0.61. Ember remains 0.40.", after_sha, fixed_images["released"]),
        ("Touch again", "A new gesture starts on Ember", after_sha, fixed_images["ember-retouched"]),
        ("Turn", "Ember 0.40 → 0.41. Merlot remains 0.61.", after_sha, fixed_images["retouched-detent"]),
    ]
    still = Image.new("RGB", (960, 409), "#344238")
    still.paste(slide(*before), (0, 0))
    still.paste(slide(*after), (0, 205))
    still.save(ROOT / "review/push3-held-encoder-before-after.png")
    anim = [slide(*item).quantize(colors=256, method=Image.Quantize.MEDIANCUT,
                                 dither=Image.Dither.FLOYDSTEINBERG) for item in slides]
    gif = ROOT / "review/push3-held-encoder-replay.gif"
    anim[0].save(gif, save_all=True, append_images=anim[1:], loop=0, duration=[2000]*7+[2500],
                 disposal=2, optimize=False)
    with Image.open(gif) as animation:
        assert animation.n_frames == len(slides) and animation.size == (960, 204)


if __name__ == "__main__":
    old, old_images = verify(ROOT / "old", False)
    fixed, fixed_images = verify(ROOT / "fixed", True)
    media(old, fixed, old_images, fixed_images)
