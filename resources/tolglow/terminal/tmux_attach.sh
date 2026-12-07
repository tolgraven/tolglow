#!/bin/sh
# Attach a Studio terminal to a tmux session, window and pane, creating each
# one that is missing and reusing it otherwise. The user's login shell runs
# this script, so tmux resolves on the login PATH even under launchd.
#
# Names arrive only as environment variables that the JVM validated against
# [A-Za-z0-9_.-]{1,64}; they are never evaluated. Studio attaches through its
# own grouped session, so selecting a window here does not move another client
# (for example the operator's own terminal) that is attached to the same session.
set -eu

session=$TOLGLOW_TMUX_SESSION
window=${TOLGLOW_TMUX_WINDOW-}
pane=${TOLGLOW_TMUX_PANE-}
dir=$TOLGLOW_TERMINAL_CWD
unset TMUX TMUX_PANE

if ! command -v tmux >/dev/null 2>&1; then
  printf 'tolglow: tmux is not on the login PATH\r\n' >&2
  exit 127
fi

if ! tmux has-session -t "=$session" 2>/dev/null; then
  created=$(tmux new-session -d -s "$session" -c "$dir" -P -F '#{window_id}')
  if [ -n "$window" ]; then
    tmux rename-window -t "$created" "$window"
    tmux set-option -w -t "$created" @tolglow-window "$window"
  fi
fi

window_id=
if [ -n "$window" ]; then
  # Prefer the window Studio tagged, then a window the operator named by hand.
  window_id=$(tmux list-windows -t "=$session" -F '#{window_id} #{@tolglow-window}' | awk -v n="$window" '$2 == n { print $1; exit }')
  if [ -z "$window_id" ]; then
    window_id=$(tmux list-windows -t "=$session" -F '#{window_id} #{window_name}' | awk -v n="$window" '$2 == n { print $1; exit }')
  fi
  if [ -z "$window_id" ]; then
    window_id=$(tmux new-window -d -t "=$session:" -n "$window" -c "$dir" -P -F '#{window_id}')
    tmux set-option -w -t "$window_id" @tolglow-window "$window"
  fi
fi

pane_id=
if [ -n "$pane" ]; then
  scope=${window_id:-=$session:}
  pane_id=$(tmux list-panes -t "$scope" -F '#{pane_id} #{@tolglow-pane}' | awk -v n="$pane" '$2 == n { print $1; exit }')
  if [ -z "$pane_id" ]; then
    pane_id=$(tmux split-window -d -t "$scope" -c "$dir" -P -F '#{pane_id}')
    tmux set-option -p -t "$pane_id" @tolglow-pane "$pane"
  fi
fi

view=$(tmux new-session -d -t "=$session" -s "$session-studio-$$" -P -F '#{session_id}')
if [ -n "$pane_id" ] && [ -z "$window_id" ]; then
  window_id=$(tmux display-message -p -t "$pane_id" '#{window_id}')
fi
if [ -n "$window_id" ]; then tmux select-window -t "$view:$window_id"; fi
if [ -n "$pane_id" ]; then tmux select-pane -t "$pane_id"; fi
# destroy-unattached would remove the detached view at once, so set it only
# after this client attaches. Detaching (closing the Studio terminal) then
# removes the view and leaves the operator's session running.
exec tmux attach-session -t "$view" \; set-option -t "$view" destroy-unattached on
