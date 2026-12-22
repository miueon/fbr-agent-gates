#!/usr/bin/env -S scala-cli shebang
//> using scala 3.9.0
//> using option -Wunused:all -Werror
//> using dep com.google.errorprone:error_prone_core:2.49.0
//> using dep com.google.errorprone:error_prone_annotation:2.49.0
//> using dep com.google.errorprone:error_prone_check_api:2.49.0
//> using resourceDir error-prone-resources
//> using file "LocalLintSupport.scala"
//> using file "RepoMetadata.scala"
//> using file "ErrorProneLocal.scala"
//> using javaOpt "--add-exports=jdk.compiler/com.sun.tools.javac.api=ALL-UNNAMED"
//> using javaOpt "--add-exports=jdk.compiler/com.sun.tools.javac.file=ALL-UNNAMED"
//> using javaOpt "--add-exports=jdk.compiler/com.sun.tools.javac.main=ALL-UNNAMED"
//> using javaOpt "--add-exports=jdk.compiler/com.sun.tools.javac.model=ALL-UNNAMED"
//> using javaOpt "--add-exports=jdk.compiler/com.sun.tools.javac.processing=ALL-UNNAMED"
//> using javaOpt "--add-exports=jdk.compiler/com.sun.tools.javac.parser=ALL-UNNAMED"
//> using javaOpt "--add-exports=jdk.compiler/com.sun.tools.javac.tree=ALL-UNNAMED"
//> using javaOpt "--add-exports=jdk.compiler/com.sun.tools.javac.util=ALL-UNNAMED"
//> using javaOpt "--add-exports=jdk.compiler/com.sun.tools.javac.code=ALL-UNNAMED"
//> using javaOpt "--add-exports=jdk.compiler/com.sun.tools.javac.comp=ALL-UNNAMED"
//> using javaOpt "--sun-misc-unsafe-memory-access=allow"

import com.mylocal.errorprone.ErrorProneScan

ErrorProneScan.main(args.toArray)
