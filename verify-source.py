import hashlib
import sys
from pathlib import Path

manifest = Path(sys.argv[1])
root = Path(sys.argv[2])
entries = manifest.read_text().splitlines()
for line in entries:
    descriptor, filename = line.split("\t")
    mode, kind, expected = descriptor.split()
    assert kind == "blob", (kind, filename)
    path = root / filename
    data = path.readlink().as_posix().encode() if mode == "120000" else path.read_bytes()
    actual = hashlib.sha1(f"blob {len(data)}\0".encode() + data).hexdigest()
    assert actual == expected, (filename, actual, expected)
print("Verified", len(entries), "Git blobs via", manifest.name)
