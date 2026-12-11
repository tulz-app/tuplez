logLevel := Level.Warn

val scalajsVersion = scala.sys.env.getOrElse("SCALAJS_VERSION", "1.20.2")

addSbtPlugin("org.scala-js" % "sbt-scalajs" % scalajsVersion)

// sbt-scalajs-crossproject 1.4.0+ requires Scala.js 1.22.0+ (and JDK 17+) and would evict the sbt-scalajs version above
addSbtPlugin("org.portable-scala" % "sbt-scalajs-crossproject" % "1.3.2")

addSbtPlugin("org.scalameta" % "sbt-scalafmt" % "2.6.2")

addSbtPlugin("com.github.sbt" % "sbt-github-actions" % "0.32.2")

addSbtPlugin("com.github.sbt" % "sbt-ci-release" % "1.12.1")

addSbtPlugin("com.github.sbt" % "sbt-git" % "3.0.0")

addSbtPlugin("org.typelevel" % "sbt-tpolecat" % "0.5.7")

addSbtPlugin("ch.epfl.scala" % "sbt-version-policy" % "3.4.0")
