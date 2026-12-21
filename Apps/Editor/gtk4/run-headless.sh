#!/bin/bash
# Run the Editor gtk4 witness suite headlessly: Xvfb display, private
# session bus, the accessibility registryd launched manually on that
# bus, and a window manager so the new window holds the X focus.
#
# The environment recipe matters on a Wayland session, cf.
# docs/gui_matrix.md (Keyboard injection on gtk4):
#  - GDK_BACKEND=x11 forces the X11 backend; without it GTK4 falls back
#    to wayland-0 in XDG_RUNTIME_DIR and the app shows on the real
#    screen instead of Xvfb;
#  - org.a11y.Bus.service carries SystemdService=, so D-Bus activation
#    would delegate to systemd --user of the graphical session: the
#    registryd is launched manually on the private bus;
#  - without a window manager the X focus stays on the root window and
#    synthesized keys reach nobody.
#
# BBT_OPTIONS can be set in the environment (default --keep_going).
# If your shell injects an LD_LIBRARY_PATH holding an incompatible
# libexpat (an editor extension can do that), prefix this script with
# 'env -u LD_LIBRARY_PATH'.
set -e
HERE="$(cd "$(dirname "$0")" && pwd)"
ROOT="$(cd "$HERE/../../.." && pwd)"
export PATH="$ROOT:$ROOT/backends/gtk4:$PATH"
export GDK_BACKEND=x11 HERE
export BBT_OPTIONS="${BBT_OPTIONS:---keep_going}"
unset WAYLAND_DISPLAY XDG_SESSION_TYPE
[ -x "$HERE/editor" ] || make -C "$HERE" -s build
xvfb-run -a -s "-screen 0 1280x1024x24" dbus-run-session -- bash -c '
  unset WAYLAND_DISPLAY XDG_SESSION_TYPE
  export GDK_BACKEND=x11
  /usr/libexec/at-spi2-registryd >/dev/null 2>&1 &
  REG=$!
  sleep 2
  metacity >/dev/null 2>&1 &
  WM=$!
  sleep 2
  cd "$HERE" || exit 1
  make -s check
  kill $REG $WM 2>/dev/null
'
rm -f "$HERE/document.txt" "$HERE/other.txt"
