package services.cinemas.uk

import play.api.libs.functional.syntax.*
import play.api.libs.json.*
import _root_.tools.WireReads.{lenient, lenientAt, lenientObject}

/** The wire shapes of a Monad box office's JSON: the folder a page embeds (`var _Folder = {…};`, also each element of `var _FolderChildren = […];`) and the answer of its list call.
 *  Every field is optional and a folder's `ExtraData` of any shape decodes (all unknown); a folder itself is a JSON object. The mapping is [[MonadBoxOfficeParser]]'s. */
object MonadWire {

  /** A folder's `ExtraData`: the film's certificate, a screening's date, time, page and room, the list's browse path. */
  final case class Extra(bbfcRating: Option[String], performanceDate: Option[String], performanceTime: Option[String], performanceUrl: Option[String], spaceData: Option[String], browseUrl: Option[String])

  /** A folder: a film's (its id, name, poster, description, `WebCopy.MAIN` text), or a screening's. */
  final case class Folder(folderId: Option[MonadFolderId], safeName: Option[String], imageId: Option[MonadImageId], description: Option[String], webCopyMain: Option[String], extra: Extra)

  /** The list call's `d` object: its `Results` (all folders, or none when one is no object) and the `Count` the box office says it holds. */
  final case class FolderList(results: Option[Seq[Folder]], count: Option[Int])

  /** The list call's answer: its `d`, none when it has no such object. */
  final case class ListAnswer(list: Option[FolderList])

  given Reads[Extra] =
    (lenient[String]("BBFCRating") and lenient[String]("FolderPerformanceDate") and lenient[String]("FolderPerformanceTime") and lenient[String]("FolderPerformanceUrl") and
      lenient[String]("FolderSpaceData") and lenient[String]("FolderBrowseUrl"))(Extra.apply)

  given Reads[Folder] = Reads.JsObjectReads.andThen(
    (lenient[String]("FolderId").map(_.map(MonadFolderId(_))) and lenient[String]("FolderSafeName") and lenient[String]("ImageId").map(_.map(MonadImageId(_))) and lenient[String]("FolderDescription") and
      lenientAt[String](__ \ "WebCopy" \ "MAIN") and lenient[Extra]("ExtraData").map(_.getOrElse(Extra(None, None, None, None, None, None))))(Folder.apply))

  given Reads[FolderList] = (lenient[Seq[Folder]]("Results") and lenient[Int]("Count"))(FolderList.apply)

  given Reads[ListAnswer] = lenientObject[FolderList]("d").map(ListAnswer(_))
}
