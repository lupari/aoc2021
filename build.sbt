name := "aoc2021"

version := "0.1"

scalaVersion := "3.7.4"

resolvers += "jitpack" at "https://jitpack.io"

libraryDependencies += "com.github.lupari" % "aoc-lib" % "1.0.0"

libraryDependencies += "org.scala-lang.modules" %% "scala-parser-combinators" % "2.3.0"

libraryDependencies += "org.scalatest" %% "scalatest" % "3.2.17" % "test"
  
scalacOptions += "-deprecation"
