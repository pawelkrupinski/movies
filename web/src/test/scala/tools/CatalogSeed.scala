package tools

import models.Catalog

import java.io.File
import java.nio.charset.StandardCharsets
import java.nio.file.Files

/** The mobile apps' bundled catalog seeds: what they must hold ([[expected]]), where they live, and the explicit
 * regeneration `sbt "web/Test/runMain tools.CatalogSeed"`. [[CatalogSeedSpec]] only compares, so no check rewrites
 * the tree it runs in.
 */
object CatalogSeed {

  val regenerateCommand: String = "sbt \"web/Test/runMain tools.CatalogSeed\""

  val seeds: Seq[String] = Seq(
    "ios/Kinowo/catalog-seed.json",
    "android/app/src/main/assets/catalog-seed.json",
  )

  /** `{"etag":<server ETag>,"catalog":<server body>}`: the ETag lets the app send `If-None-Match` before it has
   * ever fetched, and `catalog` is the exact body a 200 returns.
   */
  val expected: String = {
    val etagField = "\"" + Catalog.etag.replace("\\", "\\\\").replace("\"", "\\\"") + "\""
    s"""{"etag":$etagField,"catalog":${Catalog.json}}"""
  }

  def file(rel: String): File = new File(deploy.RepoFile.locate("build.sbt").getParentFile, rel)

  /** The seed's text, or null when the file is missing. */
  def current(rel: String): String = {
    val seed = file(rel)
    if seed.exists() then new String(Files.readAllBytes(seed.toPath), StandardCharsets.UTF_8) else null
  }

  def main(args: Array[String]): Unit =
    seeds.foreach { rel =>
      val seed = file(rel)
      seed.getParentFile.mkdirs()
      Files.write(seed.toPath, expected.getBytes(StandardCharsets.UTF_8))
      println(s"wrote $rel")
    }
}
