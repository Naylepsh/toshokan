# Entry media matching

Linking entry media (folders / archives tracked by the `entryMedia` module) to the asset / entry they are about.
`entry_media.asset_id` and `entry_media.entry_id` already exist (nullable, `ON DELETE SET NULL`).

## Link semantics
- **Entry link**: `entry_id` set, and `asset_id` set to that entry's asset (they never disagree).
- **Asset-only link**: only `asset_id` set. For fan works, and works from sites Toshokan does not scrape.
- **Unlinked**: both NULL.
- Deleting an asset or entry unlinks the media (FK `SET NULL`).
- Merging assets re-points `entry_media.asset_id` from the source to the target asset
  (`EntryMediaRepository.transferAsset`, called from `AuthorMergeService.mergeAssets`). Entry links survive on their own
  because merging re-parents entries in place. Any other future merge entry point must do the same.

## Automatic linking (at the end of every scan)
Only media with no link at all are considered. Existing links (manual or automatic) are never overwritten.

Both sides are normalized the same way: bracket groups `[..]`, `(..)`, `{..}` are dropped, punctuation is removed,
lowercased, whitespace collapsed. Trailing numbers are kept (unlike `TitleNormalizer`, which groups series titles),
because `Title 1` and `Title 2` must stay different.

Candidates, in order (the first level that has any candidate decides):
1. entry title
2. `<asset title> - <entry no>`, only for entries with a non-empty number
   (Hitomi entries have an empty number)
3. asset title, only for assets with exactly one entry (typical for doujinshi)

Within the deciding level:
- exactly one candidate (asset, entry) -> entry link
- several candidates, all in the same asset -> asset-only link
- anything else is ambiguous -> stays unlinked

Fuzzy matching never links on its own.

## Manual linking
On the reader page: a search box (htmx, asset title, at most 10 results). Each result has an entry dropdown
(first option "whole asset") and a Link button. Unlink clears both columns. The cards show the current link.

## Out of scope for v1, wanted later
- Suggestions review page: fuzzy candidates via `TitleNormalizer.areSimilar` (Levenshtein, 15%) with an Accept button.
  Needs a cheap length pre-filter, a plain pairwise run over all media x all assets is too slow.
- Asset-level normalization with `TitleNormalizer.normalize` for fan works ("which series is this about").
- Picker search over entry titles and over assets that have no entries.
- `asset:` / `title:` / `author:` search keys on the media list (now that links exist).
- Cleanup tooling for unlinked media (filter "unlinked" on the list page).
