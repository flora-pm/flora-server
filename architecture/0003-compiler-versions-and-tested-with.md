# 3. Storing compiler and tested-with information

Date: 2026-10-30

Amended: 2026-12-01

## Status

Accepted

## Context

### Current behavior

Today, Flora displays a list of "tested with" versions on the page of a package.
This data comes from a raw version expression in the cabal file. Flora expands
this expression to a list of known GHC versions that is hardcoded in the
codebase.

This design has these problems:

- The hardcoded list lags behind the actual releases. It does not contain
  9.12.3, 9.12.4, or the 9.14 series. As a result, we get tickets on GitHub
  because a package page does not show all intended versions.

- The stored result is frozen. A new GHC release does not show on old releases
  until Flora imports them again.

- Open ranges expand to many badges. `accelerate` declares `tested-with: GHC >=
  8.6`. Flora shows about 35 patch versions for it.

### Sources of compiler data

  * ghcup yaml file
  * https://endoflife.date/ghc
  * stack global hints yaml file

## Decision

### Flora will store the `tested-with` range as declared

The import will keep each `tested-with` term where the compiler flavor is
`GHC`. It will make the union of the `VersionRange` values of these terms. It
will store this union without expansion.

Flora will keep all version expressions: `== X.Y.Z`, `== X.Y`, `== X.Y.*`,
`^>=`, `>=`, `<`, intersections, and the set syntax `== { 9.4.8, 9.6.4 }`. A
version can have any number of components, for example `9.2.1.20211030`.

We will remove all the hardcoded GHC versions and utilities from the codebase.

### Version ranges in Postgres

A new Postgres range type, `version_range`, has `int[]` as its subtype.
Postgres creates the multirange type `version_multirange` from it. A version is
an `int[]`: 9.4.8 is `'{9,4,8}'`.

The type of `releases.tested_with` will change from `int[][]` to
`version_multirange`.

### Storing compiler data

The database will gain new tables:

#### `ghc_release_families`

Release families are the X.Y part of an X.Y.Z version. This table will hold
the properties that are specific to the family and not to the X.Y.Z version:

* `lts`: The release family receives long-term support.
* `end_of_life`: The release family is not recommended for use anymore.
* `end_of_active_support`: There are no further releases planned for the release family.

#### `ghc_releases`

GHC releases are numbered with an X.Y.Z versioning scheme. This table will
hold the following information:

* `version`: The X.Y.Z version as an `int[]`. A `version_multirange` can
  contain this value.

* `release_family` references the `ghc_release_families` table.

* `latest`: The version has the highest number across all release
  families. It is not necessarily the most recent release.

  For instance, 9.14.1 is tagged as `latest`. It was published on
  2025-12-19, and 9.12.4 was published later, on 2026-03-07.

#### `ghc_release_boot_libraries`

Each GHC release ships with a set of boot libraries. This table will hold one
row for each boot library of a GHC release:

* `ghc_version`: The X.Y.Z version of the GHC release, referencing `ghc_releases`.
* `package_name`: The name of the boot library.
* `package_version`: The version of the library.

The table will not have a foreign key to `packages` or `releases`, because
some listed boot library versions are not on Hackage, and the GHC data can
arrive before the index import. The compiler pages will join on the `hackage`
namespace, the name and the version. If Flora has the release, the page will
link to it. If not, the page will show the content as plain text.

The data will come from the stack global hints yaml file.

### Scheduled jobs

A new Arbiter cron will fetch the data from the upstream sources.

### Tested-with badges

The page of a package will show one badge for each row of `ghc_releases` that
`releases.tested_with` contains (`tested_with @> ghc_releases.version`).

Flora calculates the badges when it shows the page. Thus, a new GHC release
shows on old releases without a new import.

### Compiler pages

- `/compilers/ghc` will list the families, from newest to oldest. It will show
  the LTS and maintained status of each family.

- `/compilers/ghc/release/X.Y` will be the family page. It will show the LTS,
  maintained and end-of-life status.

- `/compilers/ghc/release/X.Y/X.Y.Z` will be the version page. It will show the
  release date, a link to the release notes, and the boot libraries with their versions.

### Search queries

For later search purposes, the `latest_versions` materialized view will
get a `tested_with` column of type `version_multirange`, with its content from
`releases.tested_with`.

### Backfill

The migration converts each current row of `releases.tested_with` to a
multirange of single versions (`[v,v]`). These versions are the ones that Flora
expanded from ranges with the hardcoded list. They are not the declared ranges.
For example, `accelerate` will keep about 35 single versions instead of `>= 8.6`
until Flora imports it again.

Thus, we will do the following things:

1. Manually set `package_indexes.timestamp` to NULL for each index.
2. Refresh each index.

## Consequences

- A new GHC release will show up in Flora without a code change. Package pages
  will show it for each release whose declared range contains it.

- Open ranges will show one badge for each known GHC release in the range.
  `accelerate` (`>= 8.6`) will show a badge for each release from 8.6 to the
  latest one. This list grows with each new GHC release.

- Flora will have two implementations of version range semantics: Cabal in
  Haskell and `version_multirange` in Postgres. The property tests must keep
  them in agreement.

- Flora will depend on three external sources.

## Out of scope

- MicroHs and all compilers other than GHC.
- GHC pre-releases and pulled releases on the compiler pages.
- Search syntax and search controls.
