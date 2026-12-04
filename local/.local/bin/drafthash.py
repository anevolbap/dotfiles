"""drafthash: the hash an approve: line keeps of the draft it approves.

draft_hash(path) is "sha256:" and the first 12 hex digits of the sha256 of
the file. For a .json manifest (the publish.json format of pr-shepherd) it
also covers each file the manifest lists (replies, comments, body), read
next to it: changing any of them changes the hash. A listed file that is
missing counts with a marker. Symlinks are not followed. None when `path`
cannot be read. track-entry writes the hash, pr-shepherd checks it.
"""

import hashlib
import json
import os


def read(path):
    try:
        with os.fdopen(os.open(path, os.O_RDONLY | os.O_NOFOLLOW | os.O_NONBLOCK), "rb") as f:
            return f.read()
    except OSError:
        return None


def listed(manifest):
    """The file names a publish.json manifest lists, in order."""
    try:
        m = json.loads(manifest)
    except ValueError:
        return []
    if not isinstance(m, dict):
        return []
    items = [x for key in ("replies", "comments") if isinstance(m.get(key), list)
             for x in m[key]] + [m.get("body")]
    return [x["file"] for x in items if isinstance(x, dict) and isinstance(x.get("file"), str)]


def draft_hash(path):
    data = read(path)
    if data is None:
        return None
    h = hashlib.sha256(data)
    if path.endswith(".json"):
        for name in listed(data):
            part = read(os.path.join(os.path.dirname(path), name))
            h.update(b"\0" + name.encode() + b"\0"
                     + (b"missing" if part is None else hashlib.sha256(part).digest()))
    return "sha256:" + h.hexdigest()[:12]
