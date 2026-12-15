"""Shared by the DOSBox-X runners: tree whose bin/ they test.

ZRDX_TREE names the tree (default: the project root); it is
mounted as R: so bin/, sdk/ and win32/ are read from it.
"""
import os
from pathlib import Path


def tree_root(need):
    """Return the tree root; bin/<name> must exist for need."""
    default = Path(__file__).resolve().parent.parent
    root = Path(os.environ.get("ZRDX_TREE") or default).resolve()
    for name in need:
        if not (root / "bin" / name).is_file():
            raise RuntimeError("ZRDX_TREE " + str(root)
                               + ": missing bin/" + name)
    return root
