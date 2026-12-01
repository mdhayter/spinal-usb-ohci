// Copyright Mark Hayter.
// SPDX-License-Identifier: MIT

ThisBuild / scalaVersion := "2.13.12"
ThisBuild / organization := "io.github.mdhayter"

val spinalVersion = "1.15.0"

lazy val root = (project in file("."))
  .settings(
    name := "spinal-usb-ohci",
    libraryDependencies ++= Seq(
      "com.github.spinalhdl" %% "spinalhdl-core" % spinalVersion,
      "com.github.spinalhdl" %% "spinalhdl-lib" % spinalVersion,
      compilerPlugin("com.github.spinalhdl" %% "spinalhdl-idsl-plugin" % spinalVersion)
    )
  )

fork := true
