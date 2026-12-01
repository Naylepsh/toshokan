package entryMedia

import java.net.URLEncoder
import java.nio.charset.StandardCharsets.UTF_8

import cats.syntax.all.*
import entryMedia.domain.{Tag, *}
import http.View.{NavBarItem, layout}
import library.asset.domain.{ExistingAsset, ExistingAssetEntry}
import scalatags.Text.TypedTag
import scalatags.Text.all.*

class EntryMediaView(navBarItems: List[NavBarItem]):
  def renderMedia(
      mediaList: List[EntryMedia],
      tags: Map[EntryMediaId, List[Tag]],
      links: Map[EntryMediaId, LinkInfo],
      page: Int,
      totalPages: Int,
      query: Option[String]
  ): TypedTag[String] =
    layout(
      "Entry media".some,
      div(
        cls := "mt-5",
        div(
          cls := "flex gap-2",
          form(
            method := "get",
            action := "/entry-media",
            cls    := "flex gap-2 grow",
            input(
              `type` := "search",
              name   := "q",
              value  := query.getOrElse(""),
              placeholder := "Search: words, language:english, tag:\"rough translation\"",
              cls := "input input-bordered grow"
            ),
            button(`type` := "submit", cls := "btn", "Search")
          ),
          form(
            method := "post",
            action := "/entry-media/scan",
            button(`type` := "submit", cls := "btn btn-primary", "Scan")
          )
        ),
        div(
          cls := "grid grid-cols-2 md:grid-cols-4 lg:grid-cols-6 gap-4 mt-5",
          mediaList.map(media =>
            mediaCard(media, tags.getOrElse(media.id, Nil), links.get(media.id))
          )
        ),
        div(
          cls := "join flex justify-center mt-5",
          pageLink("«", page - 1, page > 1, query),
          button(cls := "join-item btn btn-disabled", s"$page / $totalPages"),
          pageLink("»", page + 1, page < totalPages, query)
        )
      ),
      navBarItems
    )

  private def pageLink(
      label: String,
      page: Int,
      enabled: Boolean,
      query: Option[String]
  ) =
    val search = query.fold("")(q => s"&q=${URLEncoder.encode(q, UTF_8)}")
    if enabled then
      a(
        cls  := "join-item btn",
        href := s"/entry-media?page=$page$search",
        label
      )
    else button(cls := "join-item btn btn-disabled", label)

  private def mediaCard(
      media: EntryMedia,
      tags: List[Tag],
      link: Option[LinkInfo]
  ) =
    val thumbnail = media.thumbnailExt.map: _ =>
      val image = img(
        cls             := "w-full h-64 object-cover",
        src             := s"/entry-media/thumbnail/${media.id}",
        attr("loading") := "lazy"
      )
      if media.missingSince.isEmpty then
        a(href := s"/entry-media/${media.id}/read", image)
      else image
    div(
      cls := "card bg-base-100 shadow",
      thumbnail,
      div(
        cls := "card-body p-2",
        p(cls := "text-sm break-words", media.name: String),
        p(cls := "text-xs text-gray-500", s"${media.pageCount} pages"),
        media.missingSince.map: _ =>
          span(cls := "badge badge-warning", "missing"),
        link.map(linkLabel(_, "text-xs")),
        div(
          cls := "flex flex-wrap gap-1",
          tags.map: tag =>
            a(
              cls := "badge badge-outline",
              href := s"/entry-media?q=${URLEncoder.encode(tag.asSearchToken, UTF_8)}",
              tag.show
            )
        )
      )
    )

  private def linkLabel(link: LinkInfo, size: String) =
    p(
      cls := s"$size break-words",
      a(cls := "link", href := s"/assets/${link.assetId}", link.assetTitle),
      link.entry.map(entry => s" › $entry")
    )

  def renderLinkResults(
      mediaId: EntryMediaId,
      results: List[(ExistingAsset, List[ExistingAssetEntry])]
  ): TypedTag[String] =
    div(
      cls := "flex flex-col gap-1 mt-2",
      results.map: (asset, entries) =>
        form(
          method := "post",
          action := s"/entry-media/$mediaId/link",
          cls    := "flex gap-2 items-center",
          input(
            `type` := "hidden",
            name   := "assetId",
            value  := s"${asset.id}"
          ),
          span(cls := "grow break-words", asset.title: String),
          select(
            name := "entryId",
            cls  := "select select-bordered select-sm max-w-xs",
            option(value := "", "whole asset"),
            entries.map: entry =>
              option(value := s"${entry.id}", LinkInfo.entryLabel(entry))
          ),
          button(`type` := "submit", cls := "btn btn-sm btn-primary", "Link")
        )
    )

  def renderReader(
      media: EntryMedia,
      tags: List[Tag],
      link: Option[LinkInfo]
  ): TypedTag[String] =
    val linkStatus = link match
      case Some(info) =>
        div(
          cls := "flex gap-2 items-center mb-2",
          span("Linked to"),
          linkLabel(info, "text-base"),
          form(
            method := "post",
            action := s"/entry-media/${media.id}/unlink",
            button(`type` := "submit", cls := "btn btn-sm", "Unlink")
          )
        )
      case None => p(cls := "mb-2", "Not linked to any asset")
    layout(
      (media.name: String).some,
      div(
        cls := "mt-5 flex flex-col items-center",
        a(
          cls  := "btn btn-ghost self-start",
          href := "/entry-media",
          "« Back"
        ),
        form(
          method := "post",
          action := s"/entry-media/${media.id}/tags",
          cls    := "flex gap-2 w-full max-w-3xl mb-4",
          input(
            `type`      := "text",
            name        := "tags",
            value       := tags.map(_.show).mkString(", "),
            placeholder := "language:english, drama, rough translation",
            cls         := "input input-bordered grow"
          ),
          button(`type` := "submit", cls := "btn btn-primary", "Save tags")
        ),
        div(
          cls := "w-full max-w-3xl mb-4",
          linkStatus,
          input(
            `type`             := "search",
            name               := "q",
            placeholder        := "Link to an asset: search by title",
            cls                := "input input-bordered w-full",
            attr("hx-get")     := s"/entry-media/${media.id}/link-search",
            attr("hx-trigger") := "input changed delay:300ms, search",
            attr("hx-target")  := "#link-results"
          ),
          div(id := "link-results")
        ),
        (0 until media.pageCount).map: index =>
          img(
            cls             := "w-full max-w-3xl",
            src             := s"/entry-media/${media.id}/pages/$index",
            attr("loading") := "lazy"
          )
      ),
      navBarItems
    )
