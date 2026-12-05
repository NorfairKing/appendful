# Changelog for appendful-persistent

## [0.2.0.0] - 2026-12-05

### Changed

* Support `appendful` 0.2, whose server sync processor loads only the diff
  instead of the entire database.
  `serverProcessSyncWithCustomIdQuery` and `serverSyncProcessorWithCustomId`
  now take the server id field.

## [0.1.0.1] - 2023-10-09

### Added

* Compatibility with `GHC >= 9.8`

