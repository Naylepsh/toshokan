package entryMedia

import cats.effect.IO
import cats.mtl.Handle
import cats.syntax.all.*
import doobie.*
import doobie.implicits.*
import entryMedia.domain.*
import library.asset.AssetRepository
import library.asset.domain.{AssetId, EntryId}
import org.http4s.*
import org.http4s.dsl.impl.OptionalQueryParamDecoderMatcher
import org.http4s.headers.*
import org.http4s.implicits.*
import org.http4s.server.Router

class EntryMediaController(
    repository: EntryMediaRepository,
    assetRepository: AssetRepository,
    scanner: EntryMediaScanner,
    view: EntryMediaView,
    config: Config,
    xa: Transactor[IO]
) extends http.Controller:
  import http.Controller.given
  import EntryMediaController.*

  private val httpRoutes = HttpRoutes.of[IO]:
    case GET -> Root :? OptionalPageQueryParam(
          page
        ) +& OptionalSearchQueryParam(
          search
        ) =>
      val current = page.getOrElse(1).max(1)
      val raw     = search.map(_.trim).filter(_.nonEmpty)
      val query   = raw.fold(SearchQuery.empty)(SearchQuery.parse)
      (for
        mediaList <- repository.findPage(
          (current - 1) * pageSize,
          pageSize,
          query
        )
        total <- repository.count(query)
        tags  <- repository.findTags(mediaList.map(_.id))
        links <- findLinks(mediaList)
      yield (mediaList, total, tags, links))
        .transact(xa)
        .flatMap: (mediaList, total, tags, links) =>
          val totalPages = ((total + pageSize - 1) / pageSize).max(1)
          Ok(
            view.renderMedia(mediaList, tags, links, current, totalPages, raw),
            `Content-Type`(MediaType.text.html)
          )

    case POST -> Root / "scan" =>
      Handle
        .allow[ScanError]:
          scanner.scan *> SeeOther(Location(uri"/entry-media"))
        .rescue:
          case ScanError.RootUnreadable(root) =>
            InternalServerError(s"Root is not readable: $root")

    case GET -> Root / EntryMediaIdVar(id) / "read" =>
      (for
        media <- repository.findById(id)
        tags  <- repository.findTags(List(id))
        links <- findLinks(media.toList)
      yield (media, tags.getOrElse(id, Nil), links.get(id)))
        .transact(xa)
        .flatMap:
          case (Some(media), tags, link) if media.missingSince.isEmpty =>
            Ok(
              view.renderReader(media, tags, link),
              `Content-Type`(MediaType.text.html)
            )
          case _ => NotFound()

    // shortcut: searches the titles of all assets in memory, and skips assets without entries (findAll joins on entries); upgrade with a SQL search when the library gets big
    case GET -> Root / EntryMediaIdVar(
          id
        ) / "link-search" :? OptionalSearchQueryParam(
          search
        ) =>
      val words =
        search.toList.flatMap(_.toLowerCase.split("\\s+")).filter(_.nonEmpty)
      (if words.isEmpty then List.empty.pure[ConnectionIO]
       else
         assetRepository.findAll.map: assets =>
           assets
             .collect:
               case (asset, _, entries)
                   if words.forall(asset.title.toLowerCase.contains) =>
                 (asset, entries.sortBy(_.no))
             .sortBy(_._1.title)
             .take(10)
      ).transact(xa)
        .flatMap: results =>
          Ok(
            view.renderLinkResults(id, results),
            `Content-Type`(MediaType.text.html)
          )

    case req @ POST -> Root / EntryMediaIdVar(id) / "link" =>
      req
        .as[UrlForm]
        .flatMap: form =>
          val assetId =
            form.getFirst("assetId").flatMap(_.toLongOption).map(AssetId(_))
          val entryId =
            form.getFirst("entryId").flatMap(_.toLongOption).map(EntryId(_))
          assetId match
            case None => BadRequest("assetId is required")
            case Some(assetId) =>
              (for
                media <- repository.findById(id)
                found <- assetRepository.findById(assetId)
                link = found.flatMap: (_, entries) =>
                  entryId match
                    case None => Some(MediaLink.ToAsset(assetId))
                    case Some(entryId) =>
                      Option.when(entries.exists(_.id == entryId))(
                        MediaLink.ToEntry(assetId, entryId)
                      )
                _ <- (media, link).tupled.traverse_((_, link) =>
                  repository.link(id, link)
                )
              yield (media, link))
                .transact(xa)
                .flatMap:
                  case (None, _) => NotFound()
                  case (_, None) => BadRequest("Unknown asset or entry")
                  case _         => seeOtherToReader(id)

    case POST -> Root / EntryMediaIdVar(id) / "unlink" =>
      (for
        media <- repository.findById(id)
        _     <- media.traverse_(_ => repository.unlink(id))
      yield media)
        .transact(xa)
        .flatMap:
          case None    => NotFound()
          case Some(_) => seeOtherToReader(id)

    case req @ POST -> Root / EntryMediaIdVar(id) / "tags" =>
      req
        .as[UrlForm]
        .flatMap: form =>
          val tags = Tag.parseList(form.getFirst("tags").getOrElse(""))
          repository
            .findById(id)
            .flatMap:
              case None        => none.pure[ConnectionIO]
              case Some(media) => repository.setTags(id, tags).as(media.some)
            .transact(xa)
            .flatMap:
              case None => NotFound()
              case Some(_) =>
                SeeOther(
                  Location(Uri.unsafeFromString(s"/entry-media/$id/read"))
                )

    case GET -> Root / EntryMediaIdVar(id) / "pages" / IntVar(index) =>
      repository
        .findById(id)
        .transact(xa)
        .flatMap:
          case Some(media) if media.missingSince.isEmpty =>
            val path = java.nio.file.Path.of(media.path)
            EntryMediaReader
              .pageNames(path, media.kind)
              .flatMap: names =>
                names.lift(index) match
                  case None => NotFound()
                  case Some(name) =>
                    EntryMediaReader
                      .readPage(path, media.kind, name)
                      .flatMap: bytes =>
                        Ok(
                          bytes,
                          `Content-Type`(
                            MediaType
                              .forExtension(EntryMediaReader.extensionOf(name))
                              .getOrElse(MediaType.application.`octet-stream`)
                          )
                        )
          case _ => NotFound()

    case req @ GET -> Root / "thumbnail" / EntryMediaIdVar(id) =>
      repository
        .findById(id)
        .transact(xa)
        .map(_.flatMap(_.thumbnailExt))
        .flatMap:
          case None => NotFound()
          case Some(ext) =>
            StaticFile
              .fromPath(
                fs2.io.file.Path.fromNioPath(
                  EntryMediaScanner.thumbnailPath(
                    config.thumbnailDir,
                    id,
                    ext
                  )
                ),
                Some(req)
              )
              .getOrElseF(NotFound())

  val routes = Router("entry-media" -> httpRoutes)

  private def seeOtherToReader(id: EntryMediaId) =
    SeeOther(Location(Uri.unsafeFromString(s"/entry-media/$id/read")))

  private def findLinks(
      mediaList: List[EntryMedia]
  ): ConnectionIO[Map[EntryMediaId, LinkInfo]] =
    mediaList
      .flatMap(_.assetId)
      .distinct
      .traverse(id => assetRepository.findById(id).map(id -> _))
      .map: found =>
        val assetsById = found.collect { case (id, Some(asset)) =>
          id -> asset
        }.toMap
        mediaList
          .flatMap: media =>
            for
              assetId          <- media.assetId
              (asset, entries) <- assetsById.get(assetId)
              entry = media.entryId.flatMap(id => entries.find(_.id == id))
            yield media.id -> LinkInfo(
              asset.id,
              asset.title,
              entry.map(LinkInfo.entryLabel)
            )
          .toMap

object EntryMediaController:
  val pageSize = 24

  object EntryMediaIdVar:
    def unapply(str: String): Option[EntryMediaId] =
      str.toLongOption.map(EntryMediaId(_))

  object OptionalPageQueryParam
      extends OptionalQueryParamDecoderMatcher[Int]("page")

  object OptionalSearchQueryParam
      extends OptionalQueryParamDecoderMatcher[String]("q")
