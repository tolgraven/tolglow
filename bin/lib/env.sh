# Sourced by bin/ scripts: prefer the repo-local GraalVM JDK (make init TARGET=graalvm)
# so every entry point runs the one supported JVM. TOLGLOW_SYSTEM_JAVA=1 opts out.
if [[ "${TOLGLOW_SYSTEM_JAVA:-}" != 1 ]]; then
  _tolglow_jdk="$("$(dirname "${BASH_SOURCE[0]}")/../../subsystems/graalvm/bin/get-java-home")"
  if [[ -x "$_tolglow_jdk/bin/java" ]]; then
    export JAVA_HOME="$_tolglow_jdk" PATH="$_tolglow_jdk/bin:$PATH"
  fi
  unset _tolglow_jdk
fi
