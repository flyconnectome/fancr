# Changelog

## fancr (development version)

## fancr 0.5.1

- update
  [`fanc_cave_query()`](https://flyconnectome.github.io/fancr/reference/fanc_cave_query.md)
  and
  [`banc_cave_query()`](https://flyconnectome.github.io/fancr/reference/fanc_cave_query.md)
  to match changes in the underlying
  [`fafbseg::flywire_cave_query()`](https://rdrr.io/pkg/fafbseg/man/flywire_cave_query.html)
  crucially changing default from `live=TRUE` to
  `live=!is.null(version)`.
- By insisting on fafbseg \>= 0.15.0 also provides support for new
  timetravel argument / and CAVE live live query.

## fancr 0.5.0

### What’s Changed

- add fanc_cellid_table() and use it for cell ids by
  [@jefferis](https://github.com/jefferis) in
  <https://github.com/flyconnectome/fancr/pull/7>
- basic support for the BANC via
  [`with_banc()`](https://flyconnectome.github.io/fancr/reference/choose_fanc.md),
  [`banc_cave_query()`](https://flyconnectome.github.io/fancr/reference/fanc_cave_query.md),
  [`banc_cave_client()`](https://flyconnectome.github.io/fancr/reference/fanc_cave_client.md)
  by [@jefferis](https://github.com/jefferis) in
  <https://github.com/flyconnectome/fancr/pull/8>
- fix
  [`fanc_partner_summary()`](https://flyconnectome.github.io/fancr/reference/fanc_partner_summary.md)
  for banc data
- fix
  [`fanc_cellid_from_segid()`](https://flyconnectome.github.io/fancr/reference/fanc_cellid_from_segid.md)
  for when rootids=NULL

**Full Changelog**:
<https://github.com/flyconnectome/fancr/compare/v0.4.0>…v0.5.0

## fancr 0.4.0

- Update spine URL for
  [`fanc4to3()`](https://flyconnectome.github.io/fancr/reference/fanc4to3.md)
  to cope with server move
  ([\#5](https://github.com/flyconnectome/fancr/issues/5),
  [@jefferis](https://github.com/jefferis))
- FANC surf mesh by [@dokato](https://github.com/dokato) in
  <https://github.com/flyconnectome/fancr/pull/4>
- fanc to manc registration added by
  [@dokato](https://github.com/dokato) in
  <https://github.com/flyconnectome/fancr/pull/3>

### New Contributors

- @dokato made their first contribution in
  <https://github.com/flyconnectome/fancr/pull/4>

**Full Changelog**:
<https://github.com/flyconnectome/fancr/compare/v0.3.0>…v0.4.0

## fancr 0.3.0

- switch to CAVE infrastructure rather than Zetta. See
  <https://global.daf-apis.com/info/>
  ([\#1](https://github.com/flyconnectome/fancr/issues/1))
- includes update return format for
  [`fanc_change_log()`](https://flyconnectome.github.io/fancr/reference/fanc_change_log.md)

You may find that you need to generate a new token with
[`fanc_set_token()`](https://flyconnectome.github.io/fancr/reference/fanc_set_token.md)

## fancr 0.2.0

- Fast
  [`fanc_xyz2id()`](https://flyconnectome.github.io/fancr/reference/fanc_xyz2id.md)
  mapping using Itanna (spine) services (now thousands per second rather
  than 10s)
- Added
  [`fanc_change_log()`](https://flyconnectome.github.io/fancr/reference/fanc_change_log.md)
- Added
  [`dr_fanc()`](https://flyconnectome.github.io/fancr/reference/dr_fanc.md)
  function
- Added a `NEWS.md` file to track changes to the package.
