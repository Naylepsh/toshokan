package entryMedia
package domain

import library.asset.domain.*

enum MediaLink:
  case ToEntry(assetId: AssetId, entryId: EntryId)
  case ToAsset(assetId: AssetId)

  def asset: AssetId = this match
    case ToEntry(assetId, _) => assetId
    case ToAsset(assetId)    => assetId

  def entry: Option[EntryId] = this match
    case ToEntry(_, entryId) => Some(entryId)
    case ToAsset(_)          => None

/** What a linked media is shown as */
case class LinkInfo(assetId: AssetId, assetTitle: String, entry: Option[String])

object LinkInfo:
  def entryLabel(entry: ExistingAssetEntry): String =
    (entry.no: String, entry.title: String) match
      case ("", title) => title
      case (no, "")    => no
      case (no, title) => s"[$no] $title"

/** Finds the asset / entry a media name refers to, see
  * docs/entry-media-matching.md
  */
class MediaMatcher private (levels: List[Map[String, Set[MediaLink]]]):
  def find(mediaName: String): Option[MediaLink] =
    val key = MediaMatcher.normalize(mediaName)
    Option
      .when(key.nonEmpty)(key)
      .flatMap: key =>
        levels.collectFirst(Function.unlift(_.get(key))).flatMap(resolve)

  private def resolve(candidates: Set[MediaLink]): Option[MediaLink] =
    candidates.toList match
      case single :: Nil => Some(single)
      case many =>
        many.map(_.asset).distinct match
          case asset :: Nil => Some(MediaLink.ToAsset(asset))
          case _            => None

object MediaMatcher:
  private val bracketGroups = """\[[^\]]*\]|\([^)]*\)|\{[^}]*\}""".r
  private val punctuation   = """[.,\-~!?:;'"]+""".r
  private val whitespace    = """\s+""".r

  def normalize(raw: String): String =
    val withoutGroups = bracketGroups.replaceAllIn(raw, " ")
    whitespace
      .replaceAllIn(punctuation.replaceAllIn(withoutGroups, ""), " ")
      .trim
      .toLowerCase

  def make(
      assets: List[(ExistingAsset, List[ExistingAssetEntry])]
  ): MediaMatcher =
    def index(
        keyed: List[(String, MediaLink)]
    ): Map[String, Set[MediaLink]] =
      keyed
        .map((key, link) => (normalize(key), link))
        .filter((key, _) => key.nonEmpty)
        .groupMap(_._1)(_._2)
        .view
        .mapValues(_.toSet)
        .toMap

    val entryLinks = assets.flatMap: (asset, entries) =>
      entries.map(entry =>
        (asset, entry, MediaLink.ToEntry(asset.id, entry.id))
      )

    MediaMatcher(
      List(
        index(entryLinks.map((_, entry, link) => (entry.title, link))),
        index(
          entryLinks.collect:
            case (asset, entry, link) if entry.no.nonEmpty =>
              (s"${asset.title} - ${entry.no}", link)
        ),
        index(
          assets.collect:
            case (asset, entry :: Nil) =>
              (asset.title: String, MediaLink.ToEntry(asset.id, entry.id))
        )
      )
    )
