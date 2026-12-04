import json
import os
import plistlib
import subprocess
import tempfile
import unittest
from pathlib import Path
from zipfile import ZipFile

PACKAGING = Path(__file__).resolve().parents[1] / "Packaging"


class DistributionTests(unittest.TestCase):
    def test_macos_bridges_use_manifest_commits_with_staged_source_changes(self):
        with tempfile.TemporaryDirectory() as directory:
            root = Path(directory)
            revisions = []
            expected = []
            with ZipFile(root / "application-sources.zip", "w") as archive:
                for repo_name, bridge, executable in [
                    ("tolglow", "AudioBridge", "TolglowAudioBridge"),
                    ("afterglow", "CoreMIDIBridge", "AfterglowCoreMIDIBridge"),
                ]:
                    repo = root / repo_name
                    source = repo / "native" / bridge
                    source.mkdir(parents=True)
                    build = source / "build"
                    build.write_text('#!/usr/bin/env bash\ncp "$(dirname "$0")/main.c" "$1"\n')
                    build.chmod(0o755)
                    committed = f"{repo_name} committed source\n"
                    main = source / "main.c"
                    main.write_text(committed)
                    git = ["git", "-C", repo]
                    subprocess.run([*git, "init", "-q", "--template="], check=True)
                    subprocess.run([*git, "add", "native"], check=True)
                    subprocess.run([*git, "-c", "user.name=Fixture", "-c", "user.email=fixture@example.org",
                                    "commit", "-q", "--no-gpg-sign", "-m", "Committed bridge sources"], check=True)
                    revisions.append(subprocess.check_output([*git, "rev-parse", "HEAD"], text=True).strip())
                    main.write_text(f"{repo_name} staged source\n")
                    subprocess.run([*git, "add", main], check=True)
                    for entry in (repo / ".git").rglob("*"):
                        if entry.is_file():
                            archive.write(entry, entry.relative_to(root))
                    expected.append(f"{executable} {committed}")
            (root / "source-version.txt").write_text("-".join(revisions) + "\n")
            jar = root / "studio.jar"
            jar.write_text("fixture jar\n")

            tools = root / "bin"
            tools.mkdir()
            for name, script in [
                ("java", "echo GraalVM"),
                ("codesign", 'printf "%s " "${4##*/}"\ncat "$4"'),
                ("xcodegen", "exit 75"),  # Stop after both bridge signing calls.
            ]:
                tool = tools / name
                tool.write_text(f"#!/usr/bin/env bash\n{script}\n")
                tool.chmod(0o755)
            env = dict(os.environ, JAVA_HOME=str(root), PATH=f"{tools}{os.pathsep}{os.environ['PATH']}")
            result = subprocess.run([PACKAGING / "bundle-macos", jar, root / "output", root],
                                    env=env, capture_output=True, text=True, timeout=30)
            self.assertEqual(75, result.returncode, result.stderr)
            self.assertEqual("".join(expected), result.stdout)

    def test_association_uses_signing_prefix_and_only_audience_paths(self):
        document = json.loads(subprocess.check_output([PACKAGING / "audience-association", "ABCDE12345"]))
        self.assertEqual(["ABCDE12345.se.tolgraven.tolglow.ios.Clip"], document["appclips"]["apps"])
        self.assertEqual([{"appIDs": ["ABCDE12345.se.tolgraven.tolglow.ios"], "components": [{"/": "/audience/*"}]}],
                         document["applinks"]["details"])

    def test_count_the_signed_clip_in_each_variant(self):
        with tempfile.TemporaryDirectory() as directory:
            for variant, prefix in [("phone", "Payload/Phone.app/AppClips/Clip.app/"),
                                    ("tablet", "Payload/Clip.app/")]:
                info = plistlib.dumps({"CFBundleIdentifier": "se.tolgraven.tolglow.ios.Clip",
                                       "CFBundleSupportedPlatforms": ["iPhoneOS"]})
                with ZipFile(Path(directory) / (variant + ".ipa"), "w") as archive:
                    archive.writestr(prefix + "Info.plist", info)
                    archive.writestr(prefix + "Clip", b"1234")
                    archive.writestr("SwiftSupport/ignored", b"x" * 50)
            result = json.loads(subprocess.check_output([PACKAGING / "device-clip-sizes", directory]))
            self.assertEqual([{"variant": f"{variant}.ipa", "clipUncompressedFileBytes": len(info) + 4}
                              for variant in ("phone", "tablet")], result)

    def test_missing_clip_is_reported(self):
        with tempfile.TemporaryDirectory() as directory:
            result = subprocess.run([PACKAGING / "device-clip-sizes", directory], capture_output=True)
            self.assertNotEqual(0, result.returncode)
            self.assertIn(b"no exported device IPA", result.stderr)


if __name__ == "__main__":
    unittest.main()
