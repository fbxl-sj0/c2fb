"""
Project: C2FB
File: c2fb_sqlite_paths.py
Purpose: Locate the SQLite fixtures used by the Makefile and Python tools.
Responsibilities: Recognize the integrated, standalone and Coreutils layouts.
This file does not configure SQLite or generate missing fixtures.
"""

from pathlib import Path


def default_sqlite_source():
    directory = Path(__file__).resolve().parent
    companion = directory.parent / "freebasic-sqlite"
    candidates = [
        directory / "../..",  # sqlite/fb_tools/c2fb
        companion,            # c2fb beside freebasic-sqlite
    ]
    if directory.parent.name == "tools" and directory.parent.parent.name == "fb_port":
        candidates.append(directory / "../../../../freebasic-sqlite")

    for candidate in candidates:
        if (candidate / "src/sqlite.h.in").is_file() and (candidate / "fb_src").is_dir():
            return candidate.resolve()
    return companion


if __name__ == "__main__":
    print(default_sqlite_source())

# end of c2fb_sqlite_paths.py
