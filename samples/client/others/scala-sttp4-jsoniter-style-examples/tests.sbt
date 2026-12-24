// Not generated: the conformance tests and what they need.
libraryDependencies ++= Seq(
  "org.scalameta" %% "munit" % "1.1.1" % Test,
  // build.sbt keeps the macros compile-internal; the tests derive codecs of their own.
  "com.github.plokhotnyuk.jsoniter-scala" %% "jsoniter-scala-macros" % "2.45.0" % Test
)
