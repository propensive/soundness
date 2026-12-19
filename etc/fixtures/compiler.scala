// A classpath, a source and output locations, which the compilation tutorial's prose assumes
// rather than constructs: the running application's own classpath, a one-object source, and
// fresh directories under the temporary directory.
import soundness.*

import filesystemBackends.javaBaseFilesystem
import pathInterfaces.pathOnLocal
import stdios.javaLangSystemStdio
import termcapDefinitions.basicTermcap
import strategies.throwUnsafely
import systems.javaBaseSystem
import temporaryDirectories.javaBaseTemporaryDirectory

val classpath: LocalClasspath = Bundler.applicationClasspath
// The compiler's own jars stand in for themselves here: the samples are compiled, not run.
val compilerJars: LocalClasspath = Bundler.applicationClasspath
val source: Text = t"package com.example\n\nobject Main:\n  def main(args: Array[String]): Unit = ()"
val outputPath: Path on Local =
  temporaryDirectory[Path on Local] / "compiler" / Uuid()(using Random.global).show
val destination: Path on Local =
  temporaryDirectory[Path on Local] / "compiler" / Uuid()(using Random.global).show
outputPath.create[Directory](CreateFlag.Parents)

def report(importance: Compiler.Importance, file: Text, message: Text): Unit =
  Out.println(t"$importance $file: $message")
