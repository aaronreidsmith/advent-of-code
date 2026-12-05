// Root options
scalaVersion := "3.9.0"
libraryDependencies ++= Seq(
  "com.lihaoyi"            %% "ujson"                      % "4.4.3",
  "org.apache.commons"      % "commons-math3"              % "3.6.1",
  "org.apache.commons"      % "commons-text"               % "1.15.0",
  "org.jgrapht"             % "jgrapht-core"               % "1.5.3",
  "org.scala-lang.modules" %% "scala-parallel-collections" % "1.3.0",
  "org.scala-lang.modules" %% "scala-parser-combinators"   % "2.5.0",
  "org.scalatest"          %% "scalatest"                  % "3.2.20" % Test,
  "tools.aqua"              % "z3-turnkey"                 % "5.3.3" // Pulls in com.microsoft.z3
)
scalacOptions ++= Seq("-deprecation", "-no-indent", "-Wunused:imports", "-Wunused:privates", "-Wunused:locals")

// Compile options
Compile / mainClass    := Some("io.github.aaronreidsmith.AdventOfCode")
Compile / compileOrder := CompileOrder.JavaThenScala

// Run options
run / fork           := true
run / javaOptions    := Seq("-Xms1G", "-Xmx8G")
run / outputStrategy := Some(StdoutOutput)

// Test options
Test / envVars            := Map("IS_TEST" -> "true")
Test / fork               := true
Test / testForkedParallel := true
