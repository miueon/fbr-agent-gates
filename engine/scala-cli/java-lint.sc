#!/usr/bin/env -S scala-cli shebang
//> using scala 3.9.0
//> using option -Wunused:all -Werror
//> using option "-Wconf:msg=should not contain:s"
//> using javaOpt "--sun-misc-unsafe-memory-access=allow"
//> using javaOpt "-Dcats.effect.warnOnNonMainThreadDetected=false"
//> using file "LocalLintSupport.scala"
//> using file "RepoMetadata.scala"
//> using file "JavaLint.scala"

import com.mylocal.linter.JavaLint

JavaLint.main(args.toArray)
