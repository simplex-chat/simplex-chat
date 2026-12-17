#!/usr/bin/env python3

import sys

import pyatspi

SHOWN_STATES = {"focused", "focusable", "selected", "active", "selectable", "editable"}


def states(acc):
    try:
        names = (getattr(s, "value_nick", str(s)) for s in acc.getState().getStates())
        return ",".join(sorted(n for n in names if n in SHOWN_STATES))
    except Exception as e:
        return f"error {e}"


def line(acc):
    try:
        return f'{acc.getRoleName()} "{acc.name}" [{states(acc)}]'
    except Exception as e:
        return f"<error {e}>"


def walk(acc, depth):
    print("  " * depth + line(acc))
    if depth > 14:
        return
    try:
        count = acc.childCount
    except Exception:
        return
    for i in range(count):
        try:
            child = acc.getChildAtIndex(i)
        except Exception as e:
            print("  " * (depth + 1) + f"<child {i}: error {e}>")
            continue
        if child is not None:
            walk(child, depth + 1)


def tree():
    desktop = pyatspi.Registry.getDesktop(0)
    print(f"desktop: {desktop.childCount} applications")
    for i in range(desktop.childCount):
        app = desktop.getChildAtIndex(i)
        if app is not None:
            walk(app, 1)


if __name__ == "__main__" and sys.argv[1:] == ["tree"]:
    tree()
