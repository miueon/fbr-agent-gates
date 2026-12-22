#!/usr/bin/env bash
# Launcher: prefers the prebuilt JAR (fast path) over the interpreted Scala CLI entrypoint.
# Build the JARs once with: `just lint-jars`. If the JAR is absent, falls back to `error-prone-scan.sc`.
# The --add-exports flags are required because Error Prone drives jdk.compiler in-process.

set -euo pipefail

cd "$(dirname "$0")/.."

JAR="tools/.dist/error-prone.jar"
if [ -f "$JAR" ]; then
  exec java \
    --add-exports=jdk.compiler/com.sun.tools.javac.api=ALL-UNNAMED \
    --add-exports=jdk.compiler/com.sun.tools.javac.file=ALL-UNNAMED \
    --add-exports=jdk.compiler/com.sun.tools.javac.main=ALL-UNNAMED \
    --add-exports=jdk.compiler/com.sun.tools.javac.model=ALL-UNNAMED \
    --add-exports=jdk.compiler/com.sun.tools.javac.processing=ALL-UNNAMED \
    --add-exports=jdk.compiler/com.sun.tools.javac.parser=ALL-UNNAMED \
    --add-exports=jdk.compiler/com.sun.tools.javac.tree=ALL-UNNAMED \
    --add-exports=jdk.compiler/com.sun.tools.javac.util=ALL-UNNAMED \
    --add-exports=jdk.compiler/com.sun.tools.javac.code=ALL-UNNAMED \
    --add-exports=jdk.compiler/com.sun.tools.javac.comp=ALL-UNNAMED \
    --sun-misc-unsafe-memory-access=allow \
    -jar "$JAR" "$@"
else
  exec ./tools/error-prone-scan.sc "$@"
fi
