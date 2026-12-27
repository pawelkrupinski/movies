// THE COMPILED build.sbt NAMES ITS SETTINGS' LINES AS THEY ARE NOW. sbt keeps each `.sbt` file's compiled definitions in
// project/target/config-classes under a hash of their text, and `:=` compiles its line number into them. Lines added
// ABOVE an unchanged definition leave its hash alone, so sbt loads the class compiled before, old line numbers and all --
// from the CI build cache or in a kept server's reload alike. `stageDefinitions` (ImageInputs.scala) then names the
// wrong lines of build.sbt (Main #4155: six comment lines, and ImagePathGateSpec read whole projects as one setting).
//
// This build loads before build.sbt is evaluated, so its compile drops those classes whenever a root `.sbt` file is not
// the one they were compiled from. The stamp lies beside them: the build cache carries both or neither.
Compile / sourceGenerators += Def.task {
  val stamp   = target.value / "config-classes.sources"
  val sources = (baseDirectory.value.getParentFile * "*.sbt").get().sortBy(_.getName)
    .map(file => s"${file.getName} ${Hash.toHex(Hash(file))}").mkString("\n")
  if (!stamp.isFile || IO.read(stamp) != sources) {
    IO.delete(target.value / "config-classes")
    IO.write(stamp, sources)
  }
  Seq.empty[File]
}.taskValue
