package app.wiring

import cats.effect.IO
import doobie.Transactor
import entryMedia.*
import entryMedia.domain.Config
import http.View.NavBarItem

case class EntryMediaModule(controller: EntryMediaController)

object EntryMediaModule:
  def make(
      library: LibraryModule,
      config: Config,
      navBarItems: List[NavBarItem],
      xa: Transactor[IO]
  ): EntryMediaModule =
    val repository = EntryMediaRepository.make
    val scanner =
      EntryMediaScanner.make(repository, library.assetRepository, config, xa)
    val view = EntryMediaView(navBarItems)
    EntryMediaModule(
      EntryMediaController(
        repository,
        library.assetRepository,
        scanner,
        view,
        config,
        xa
      )
    )
