// Scala is the programming language (this project runs on the JVM).
// We pin the exact version we want. Not the version of sbt.
scalaVersion := "3.10.1"

// Metadata to identify this project; not strictly necessary.
version      := "0.0.1"
organization := "de.tu-darmstadt.stg"

// Compiler settings shared between projects, defined in project/Settings.scala.
// They turn on a set of useful warnings that catch likely mistakes in your code
// at compile time (e.g. -Werror makes warnings into errors so code won't compile
// until fixed, -Yexplicit-nulls makes null less sneaky, -Wsafe-init checks that
// objects are initialized before use). Applied to every project, main and tests.
Settings.strictScalacFlags

// Sets the compiled output ("class file") format for the given JDK version.
// 17 is the lowest version supported by Scala 3.9 and newer,
// and this makes sure we dont accidentally make use of newer APIs
Settings.javaOutputVersion(17)

// "lazy val copl = project.in(file("."))" declares a build project that lives in
// the current directory ("file(".")"). The ".settings(...)" block configures it.
lazy val copl = project.in(file("."))
  .settings(
    // the name of the project, used for the compiled output / artifacts
    name := "copl",

    // "libraryDependencies" tells sbt to download libraries (external code) we use.
    // Each entry has an organization, an artifact name, and a version.
    // You likely only need the test library, the others are for parts of the code
    // that is not used by the course directly
    libraryDependencies ++= Seq(
      // `%%` adds the Scala version suffix automatically ("munit" -> "munit_3").
      // `% Test` means the library is only needed to compile/run the tests.
      "org.scalameta" %% "munit" % "1.3.6" % Test,
      // LSP and parser library for an experimental LSP server implementation
      "org.eclipse.lsp4j"  % "org.eclipse.lsp4j" % "1.0.0",
      "com.github.j-mie6" %% "parsley"           % "4.6.2",
      // utility library used for a CLI tool
      "de.rmgk.slips" %% "slips" % "0.20.0",
    ),

    // Add extra scala source directories that are compiled as part of the normal
    // build but not part of the main repository (for access control reasons).
    // Having these directories not exist is fine.
    Compile / unmanagedSourceDirectories += baseDirectory(_ / "Tasks/src/main/scala").value,
    Test / unmanagedSourceDirectories += baseDirectory(_ / "Tasks/src/test/scala").value,
  )
