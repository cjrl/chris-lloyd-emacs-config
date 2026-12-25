#!/usr/bin/env python3
"""Set the X11 background color of a window and everything inside it.

Usage: x-window-background.py WINDOW-ID RRGGBB

Without one, an X window is black until its program first paints it.
"""
import ctypes as C
import sys

x = C.CDLL("libX11.so.6")
ulong, ptr = C.c_ulong, C.c_void_p
x.XOpenDisplay.restype = ptr
x.XSetWindowBackground.argtypes = [ptr, ulong, ulong]
x.XQueryTree.argtypes = [ptr, ulong] + [ptr] * 4
x.XSync.argtypes = [ptr, C.c_int]
x.XFree.argtypes = [ptr]
ignore = C.CFUNCTYPE(C.c_int, ptr, ptr)(lambda *_: 0)
x.XSetErrorHandler(ignore)

display = x.XOpenDisplay(None)
if not display:
    sys.exit("no X display")
color = 0xFF000000 | int(sys.argv[2], 16)


def paint(window):
    x.XSetWindowBackground(display, window, color)
    root, parent, children, n = ulong(), ulong(), C.POINTER(ulong)(), C.c_uint()
    if x.XQueryTree(display, window, *map(C.byref, (root, parent, children, n))):
        for child in children[:n.value]:
            paint(child)
        if children:
            x.XFree(children)


paint(int(sys.argv[1], 0))
x.XSync(display, 0)
