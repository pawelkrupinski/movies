// the ratchets library's build export (vendor/ratchets/sbt/RatchetsExport.scala: `ratchetsExport`, what the coupling tasks read)
Compile / unmanagedSourceDirectories += baseDirectory.value.getParentFile / "vendor" / "ratchets" / "sbt"
