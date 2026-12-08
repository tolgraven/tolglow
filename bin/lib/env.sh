# Sourced by bin/ scripts. Puts the repo-local toolchains (make init) first on PATH so
# every entry point runs the pinned JVM, Node, Leiningen and XcodeGen, and provides
# `ensure <command>...`, which installs a missing tool before use.
# TOLGLOW_SYSTEM_TOOLS=1 keeps whatever is already on PATH.
# Works when sourced from bash or zsh. A git worktree without its own toolchains
# uses the main checkout's (subsystems/<tool>/current), so it needs no `make init`.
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

# The subsystems/ that holds installed toolchains: this checkout's, else the main
# checkout's when this is a git worktree, else this checkout's (nothing installed).
_tolglow_toolchains() {
  local own="$_tolglow_root/subsystems" common main
  if [[ ! -e "$own/graalvm/current" ]]; then
    common="$(git -C "$_tolglow_root" rev-parse --path-format=absolute --git-common-dir 2>/dev/null)" || common=
    main="${common%/.git}"
    if [[ -n "$common" && "$main" != "$common" && -e "$main/subsystems/graalvm/current" ]]; then
      echo "$main/subsystems"; return 0
    fi
  fi
  echo "$own"
}

# Major version of the java on PATH, or nothing.
_tolglow_java_major() {
  command -v java >/dev/null || return 0
  java -version 2>&1 | sed -nE 's/.* version "([0-9]+).*/\1/p' | head -n 1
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
  if [[ -z "${JAVA_HOME:-}" ]] || [[ "$("$JAVA_HOME/bin/java" -version 2>&1 | sed -nE 's/.* version "([0-9]+).*/\1/p' | head -n 1)" != 25 ]]; then
    home="$(java -XshowSettings:properties -version 2>&1 | sed -nE 's/^ *java.home = (.*)$/\1/p')"
    [[ -n "$home" ]] && export JAVA_HOME="$home"
  fi
  return 0
}

_tolglow_activate() {
  [[ "${TOLGLOW_SYSTEM_TOOLS:-}" == 1 ]] && return 0
  local sub jdk
  sub="$(_tolglow_toolchains)"
  jdk="$("$sub/graalvm/bin/get-java-home")"
  [[ -x "$jdk/bin/java" ]] && export JAVA_HOME="$jdk" PATH="$jdk/bin:$PATH"
  [[ -x "$sub/node/current/bin/node" ]] && PATH="$sub/node/current/bin:$PATH"
  [[ -x "$sub/leiningen/current/bin/lein" ]] && PATH="$sub/leiningen/current/bin:$PATH"
  [[ -x "$sub/xcodegen/current/xcodegen/bin/xcodegen" ]] && PATH="$sub/xcodegen/current/xcodegen/bin:$PATH"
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
      if [[ -n "$sub" ]]; then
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
