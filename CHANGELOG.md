# Changelog

## 0.2 (2026-03-12)

### Changed

- Replace argument `first` by skiprows in procedures `read_column` and
  `read_opcol`
- Replace argument `last` by nrows in procedures `read_column` and
  `read_opcol`

### Added

- Add functionality to read one of several columns, with new argument
  usecol of procedures `read_column` and `read_opcol`
- Overload interface `read_column` for a double precision column

### Fixed

- Check compiler and compiler flags (e4c47ce3, 7a4a5e60, b6b8ca4f)
- Do not always set choices of `CMAKE_BUILD_TYPE` (e5439bed)
- Exclude multi-configuration generator
