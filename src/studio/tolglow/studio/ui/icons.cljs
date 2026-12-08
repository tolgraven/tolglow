(ns tolglow.studio.ui.icons
  "Lucide icon names for button labels (Joen chose Lucide everywhere). A
  button shows its icon from `data-icon`; resources/studio/icons.css maps each
  name to its SVG (regenerate with dev/studio/icons-css.mjs)."
  (:require [clojure.string :as str]))

(def phrases
  "Whole labels (or label prefixes) with their own icon."
  {"attach tmux" "terminal" "documentation" "book-open" "end shell" "square"
   "export show" "download" "import show" "upload" "new file" "file-plus"
   "new workspace" "plus" "open file" "file" "open shell" "terminal"
   "read disk version" "hard-drive-download" "restore show" "history" "run check" "list-checks"
   "run checks" "list-checks" "save file" "save" "send ctrl-c" "octagon-x"
   "shortcuts" "keyboard" "show files" "folder"})

(def words
  "Icon for a label's first word."
  {"+" "plus" "accent" "sparkle" "add" "plus" "adopt" "check" "append" "plus" "apply" "check"
   "arm" "zap" "assign" "link-2" "audition" "headphones" "bind" "link" "blend" "blend"
   "block" "ban" "calibrate" "crosshair" "cancel" "x" "check" "list-checks" "clear" "eraser"
   "close" "x" "complete" "check" "confirm" "check" "connect" "plug"
   "contribute" "cloud-upload" "controls" "sliders-horizontal" "copy" "copy" "create" "plus"
   "delete" "trash-2" "detach" "square-arrow-out-up-right" "discard" "circle-x"
   "discover" "radar" "done" "check" "down" "arrow-down" "drive" "gauge"
   "drop" "arrow-down-to-line" "duplicate" "copy" "earlier" "chevron-left" "edit" "pencil"
   "enable" "power" "end" "square" "enlarge" "maximize-2" "evaluate" "play" "export" "download"
   "find" "search" "fit" "scan" "forget" "x" "full" "maximize-2" "generate" "sparkles"
   "identify" "locate" "import" "upload" "inspect" "scan-search" "interrupt" "octagon-x"
   "keep" "check" "later" "chevron-right" "launch" "play" "learn" "ear" "leave" "log-out"
   "link" "link" "list" "list" "load" "folder-open" "longer" "plus" "make" "plus"
   "map" "git-merge" "move" "move" "new" "plus" "next" "chevron-right" "ok" "check"
   "open" "external-link" "options" "settings-2" "order" "list-ordered" "place" "map-pin"
   "pop" "square-arrow-out-up-right" "prepare" "wand-sparkles" "preview" "eye"
   "previous" "chevron-left" "publish" "cloud-upload" "record" "circle-dot" "redo" "redo-2"
   "redock" "panel-bottom" "refresh" "refresh-cw" "register" "plus" "release" "hand"
   "reload" "refresh-cw" "remove" "trash-2" "replace" "replace" "reroll" "shuffle"
   "reset" "rotate-ccw" "reshuffle" "shuffle" "restore" "history" "resume" "play"
   "retry" "refresh-cw" "reverse" "arrow-left-right" "review" "eye" "revoke" "ban"
   "revoke…" "ban" "save" "save" "sculpt" "shapes" "search" "search" "send" "send"
   "set" "check" "shorter" "minus" "show" "eye" "signal" "activity" "stage" "layers"
   "start" "play" "stop" "square" "throw" "send" "turn" "power" "undo" "undo-2"
   "unlink" "unlink" "up" "arrow-up" "use" "check" "write" "pencil-line" "×" "x"
   "‹" "chevron-left" "›" "chevron-right" "↑" "arrow-up" "↓" "arrow-down" "↺" "rotate-ccw"
   "↻" "refresh-cw" "−" "minus" "⌨" "keyboard" "⛶" "maximize-2" "✎" "pencil" "✕" "x"
   "⧉" "copy"
   "build" "hammer" "capture" "circle-dot" "defaults" "rotate-ccw" "disconnect" "unplug" "expand" "maximize-2"
   "hide" "eye-off" "history" "history" "pause" "pause" "pip" "picture-in-picture-2" "play" "play" "share" "share-2"
   "pair" "link" "sync" "refresh-cw" "reconnect" "refresh-cw" "saving…" "save" "saving" "save" "loading…" "folder-open" "connecting…" "plug" "stopping…" "square" "starting…" "play" "opening…" "external-link"
   "creating" "plus" "read" "hard-drive-download" "toggle" "toggle-left" "test" "flask-conical" "select" "mouse-pointer-click" "retire" "archive" "rename" "pencil" "pin" "pin" "unpin" "pin-off" "solo" "headphones" "mute" "volume-x" "unmute" "volume-2" "plume" "cloud-fog" "fog" "cloud-fog"})

(defn label-icon
  "The Lucide icon name for a button label, or nil when none fits."
  [label]
  (when (string? label)
    (let [l (str/lower-case (str/trim label))]
      (or (some (fn [[p icon]] (when (or (= l p) (str/starts-with? l (str p " "))) icon)) phrases)
          (get words (first (str/split l #"\s+")))))))
