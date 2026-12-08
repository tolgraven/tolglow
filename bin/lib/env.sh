# Sourced by bin/ scripts. Puts the repo-local toolchains (make init) first on PATH so
# every entry point runs the pinned JVM, Node, Leiningen and XcodeGen, and provides
# `ensure <command>...`, which installs a missing tool before use.
# TOLGLOW_SYSTEM_TOOLS=1 keeps whatever is already on PATH.
# Works when sourced from bash or zsh. A git worktree uses the main checkout's
# installed toolchains (subsystems/<tool>/current) for any it lacks, so it needs no
# `make init`.
if [[ -n "${ZSH_VERSION:-}" ]]; then
  eval '_tolglow_source="${(%):-%x}"'
else
  _tolglow_source="${BASH_SOURCE[0]:-}"
fi
if [[ -z "$_tolglow_source" || ! -f "$_tolglow_source" ]]; then
  echo "bin/lib/env.sh: cannot tell where it was sourced from; source it from bash or zsh by path" >&2
  return 78 2>/dev/null || exit 78
fi
_tolglow_root="$(cd "$(dirname "$_tolglow_source")/../.." && pwd)"
unset _tolglow_source
if [[ ! -d "$_tolglow_root/subsystems/graalvm/bin" ]]; then
  echo "bin/lib/env.sh: $_tolglow_root is not a Tolglow checkout (no subsystems/)" >&2
  return 78 2>/dev/null || exit 78
fi

# The main checkout's subsystems/ when this is a git worktree, else nothing.
_tolglow_main_subsystems() {
  local common main
  common="$(cd "$_tolglow_root" && cd "$(git rev-parse --git-common-dir 2>/dev/null)" 2>/dev/null && pwd)" || return 0
  main="$(dirname "$common")"
  [[ "$(basename "$common")" == .git && "$main" != "$_tolglow_root" && -d "$main/subsystems" ]] && echo "$main/subsystems"
  return 0
}

# subsystems/<tool> with an installed `current`: this checkout's, else the main
# checkout's, else this checkout's (nothing installed; downloads go here).
_tolglow_tool() {
  local own="$_tolglow_root/subsystems/$1" main
  if [[ ! -e "$own/current" ]]; then
    main="$(_tolglow_main_subsystems)"
    [[ -n "$main" && -e "$main/$1/current" ]] && { echo "$main/$1"; return 0; }
  fi
  echo "$own"
}

# Major version of the java on PATH, or nothing.
_tolglow_java_major() {
  command -v java >/dev/null || return 0
  java -version 2>&1 | sed -nE 's/.* version "([0-9]+).*/\1/p' | head -n 1
}

# java.home of the given java executable, or nothing.
_tolglow_java_home() {
  [[ -x "$1" ]] || command -v "$1" >/dev/null || return 0
  "$1" -XshowSettings:properties -version 2>&1 | sed -nE 's/^ *java.home = (.*)$/\1/p' | head -n 1
}

# Java 25 is the only supported JVM. Lein wrappers such as Homebrew's pick their
# own JAVA_HOME when none is set, so set it to the java this check accepted.
_tolglow_require_java25() {
  local major home
  major="$(_tolglow_java_major)"
  if [[ "$major" != 25 ]]; then
    echo "Tolglow needs Java 25, but java on PATH is ${major:-missing}." >&2
    echo "  Install the pinned JDK: $_tolglow_root/subsystems/graalvm/bin/download (or make init)." >&2
    return 78
  fi
  home="$(_tolglow_java_home java)"
  [[ -n "$home" && "$(_tolglow_java_home "${JAVA_HOME:-/nonexistent}/bin/java")" != "$home" ]] && export JAVA_HOME="$home"
  # Leiningen prefers LEIN_JAVA_CMD over JAVA_HOME.
  unset LEIN_JAVA_CMD
  return 0
}

_tolglow_activate() {
  [[ "${TOLGLOW_SYSTEM_TOOLS:-}" == 1 ]] && return 0
  local jdk node lein xcodegen
  jdk="$("$(_tolglow_tool graalvm)/bin/get-java-home")"
  node="$(_tolglow_tool node)/current/bin" lein="$(_tolglow_tool leiningen)/current/bin"
  xcodegen="$(_tolglow_tool xcodegen)/current/xcodegen/bin"
  [[ -x "$jdk/bin/java" ]] && export JAVA_HOME="$jdk" PATH="$jdk/bin:$PATH"
  [[ -x "$node/node" ]] && PATH="$node:$PATH"
  [[ -x "$lein/lein" ]] && PATH="$lein:$PATH"
  [[ -x "$xcodegen/xcodegen" ]] && PATH="$xcodegen:$PATH"
  export PATH
}

# ensure <command>...: pinned subsystem when Tolglow has one, else the system package
# manager. lein and java also need Java 25: the pinned JDK is installed when the java
# on PATH is another version, and with TOLGLOW_SYSTEM_TOOLS=1 they refuse instead.
ensure() {
  local cmd sub
  for cmd in "$@"; do
    if ! command -v "$cmd" >/dev/null; then
      case "$cmd" in
        java|native-image) sub=graalvm ;;
        node|npm|npx) sub=node ;;
        lein) sub=leiningen ;;
        xcodegen) sub=xcodegen ;;
        *) sub= ;;
      esac
      if [[ -n "$sub" && "${TOLGLOW_SYSTEM_TOOLS:-}" != 1 ]]; then
        echo "$cmd is missing; installing the pinned $sub" >&2
        "$_tolglow_root/subsystems/$sub/bin/download" >&2
        _tolglow_activate
      elif [[ "$(uname -s)" == Darwin ]]; then
        command -v brew >/dev/null || { echo "$cmd is missing and Homebrew is not installed (https://brew.sh)" >&2; return 69; }
        echo "$cmd is missing; brew install $cmd" >&2
        brew install "$cmd" >&2
      elif command -v apt-get >/dev/null; then
        echo "$cmd is missing; apt-get install $cmd" >&2
        sudo apt-get install -y "$cmd" >&2
      else
        echo "$cmd is missing; install it with your package manager" >&2
        return 69
      fi
      command -v "$cmd" >/dev/null || { echo "$cmd is still missing" >&2; return 69; }
    fi
    if [[ "$cmd" == lein || "$cmd" == java ]]; then
      if [[ "$(_tolglow_java_major)" != 25 && "${TOLGLOW_SYSTEM_TOOLS:-}" != 1 ]]; then
        echo "java on PATH is not Java 25; installing the pinned graalvm" >&2
        "$_tolglow_root/subsystems/graalvm/bin/download" >&2 && _tolglow_activate
      fi
      _tolglow_require_java25 || return 78
    fi
  done
}

_tolglow_activate
