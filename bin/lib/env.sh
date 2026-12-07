# Sourced by bin/ scripts. Puts the repo-local toolchains (make init) first on PATH so
# every entry point runs the pinned JVM, Node, Leiningen and XcodeGen, and provides
# `ensure <command>...`, which installs a missing tool before use.
# TOLGLOW_SYSTEM_TOOLS=1 keeps whatever is already on PATH.
_tolglow_root="$(cd "$(dirname "${BASH_SOURCE[0]}")/../.." && pwd)"

_tolglow_activate() {
  [[ "${TOLGLOW_SYSTEM_TOOLS:-}" == 1 ]] && return 0
  local sub="$_tolglow_root/subsystems" jdk
  jdk="$("$sub/graalvm/bin/get-java-home")"
  [[ -x "$jdk/bin/java" ]] && export JAVA_HOME="$jdk" PATH="$jdk/bin:$PATH"
  [[ -x "$sub/node/current/bin/node" ]] && PATH="$sub/node/current/bin:$PATH"
  [[ -x "$sub/leiningen/current/bin/lein" ]] && PATH="$sub/leiningen/current/bin:$PATH"
  [[ -x "$sub/xcodegen/current/xcodegen/bin/xcodegen" ]] && PATH="$sub/xcodegen/current/xcodegen/bin:$PATH"
  export PATH
}

# ensure <command>...: pinned subsystem when Tolglow has one, else the system package manager.
ensure() {
  local cmd sub
  for cmd in "$@"; do
    command -v "$cmd" >/dev/null && continue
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
  done
}

_tolglow_activate
