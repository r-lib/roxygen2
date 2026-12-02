# Changelog

## roxygen2 (development version)

## roxygen2 8.1.2

CRAN release: 2026-12-01

- Fix for change in upcoming R-devel release.
- Package documentation now shows RORs as plain text rather than links,
  since ror.org’s rate limiting frequently caused `R CMD check` URL
  checks to fail
  ([\#1933](https://github.com/r-lib/roxygen2/issues/1933)).
- [`roxygenize()`](https://roxygen2.r-lib.org/dev/reference/roxygenize.md)
  can now use a roclet defined in the package being documented,
  e.g. `roclets = "mypkg::my_roclet"` when documenting mypkg, without
  mypkg needing to be installed. Roclets are now found after the package
  code is loaded.

## roxygen2 8.1.1

CRAN release: 2026-10-08

- roxygen2 now recognises the walrus operator `:=` as assignment, so S7
  code like `Foo := new_class()` is documented the same as
  `Foo <- new_class()`
  ([\#1916](https://github.com/r-lib/roxygen2/issues/1916)).
- S7 method usage is now wrapped in `\special{}`, so documenting methods
  with extra arguments no longer triggers “codoc mismatches” in
  `R CMD check` (RConsortium/S7#725).
- `@importFrom` now double-quotes non-syntactic names (like
  `` `model<-` ``) in the combined `importFrom()` directive, working
  around a base R bug that only strips backticks from the first name in
  a directive and broke installation of packages that re-export such
  functions ([\#1915](https://github.com/r-lib/roxygen2/issues/1915)).
- `@inherit` and friends once again find external topics whose name
  needs backticks, like `` pkg::`foo-class` ``
  ([@taekop](https://github.com/taekop),
  [\#1918](https://github.com/r-lib/roxygen2/issues/1918)).
- `@inherit foo returns` now inherits the return value, like
  `@inherit foo return`, instead of warning about an unknown type
  ([@taekop](https://github.com/taekop),
  [\#1919](https://github.com/r-lib/roxygen2/issues/1919)).
- `@inheritParams` with an argument filter (e.g. `@inheritParams foo z`)
  no longer fails when the source topic documents multiple arguments
  with a shared description (e.g. `@param x,y x and y`)
  ([\#1925](https://github.com/r-lib/roxygen2/issues/1925)).

## roxygen2 8.1.0

CRAN release: 2026-08-04

- Markdown support:
  - Multibyte characters inside Rd tags are now handled correctly;
    previously a tag like `\code{café}` would corrupt the markdown
    processing of the text that followed it.
  - Warnings triggered by an `rd_family_title` prefix (e.g. for an
    unsupported level 1 heading) no longer error.
  - Link targets and inherited Rd topics are now resolved with cached
    indexes provided by the new rdtools package, replacing repeated
    [`help()`](https://rdrr.io/r/utils/help.html) calls and roxygen2’s
    own topic lookup and package-qualification code. This substantially
    speeds up documenting packages with many cross-references, e.g. Rd
    generation for testthat is nearly twice as fast.
- `DESCRIPTION`:
  - The migration from `RoxygenNote` to `Config/roxygen2/version` now
    happens whenever it’s needed, not just when the roxygen2 version has
    changed. This fixes two cases where the deprecated `RoxygenNote`
    field was left in `DESCRIPTION` forever: when a collaborator using
    roxygen2 7.x re-added it after the package had already been
    migrated, and when its value happened to match the installed version
    ([\#1876](https://github.com/r-lib/roxygen2/issues/1876)).
  - `Config/roxygen2/` flag fields (like `markdown`) are now parsed
    case-insensitively, so `true` and `True` work as well as `TRUE`, and
    an invalid value gives a clear error
    ([\#1875](https://github.com/r-lib/roxygen2/issues/1875)).
  - The automatic usage for a data object now recognises all the ways of
    setting `LazyData` to true, e.g. `yes`, `Yes`, and `True`
    ([@jranke](https://github.com/jranke),
    [\#1881](https://github.com/r-lib/roxygen2/issues/1881)).
- `NAMESPACE`:
  - `@import` now inserts the directive as is when it contains a comma,
    making it possible to use other forms like
    `@import rlang, except = ":="`.
  - `@importFrom` now generates a single multi-line `importFrom()`
    directive per package instead of one directive per symbol. This
    fixes a performance issue with
    [`loadNamespace()`](https://rdrr.io/r/base/ns-load.html) for
    packages that import many symbols.
  - `@importFrom`, `@importClassesFrom`, and `@importMethodsFrom` now
    accept multi-line input, restoring the ability to spread imports
    across multiple lines for readability. Continuation lines must use a
    hanging indent, so the tag ends at the first unindented or blank
    line, and content after it (e.g. from a forgotten `@examples`) is no
    longer silently absorbed into the namespace
    ([\#1890](https://github.com/r-lib/roxygen2/issues/1890)).
- `@inheritParams` no longer errors when a topic uses argument selection
  in more than one tag, e.g. `@inheritParams a x` followed by
  `@inheritParams b y`
  ([\#1879](https://github.com/r-lib/roxygen2/issues/1879)). If the same
  source is used in multiple tags, the union of their selections is now
  inherited, rather than the selections being ignored, so an unfiltered
  tag inherits every parameter.
- `@section` titles can now contain code that includes a colon
  ([\#1878](https://github.com/r-lib/roxygen2/issues/1878)).
- S7 methods for `[`, `[[`, `[<-`, and `[[<-` now generate valid usage
  ([\#1883](https://github.com/r-lib/roxygen2/issues/1883)).
- `setAs()` and `setGroupGeneric()` are now recognised, so they get the
  same automatic alias and `\usage` as `setMethod()` and `setGeneric()`,
  fixing the “Rd files without ” note from `R CMD check`
  ([\#1908](https://github.com/r-lib/roxygen2/issues/1908)).

## roxygen2 8.0.0

CRAN release: 2026-05-01

- roxygen2 now requires R 4.1
  ([\#1632](https://github.com/r-lib/roxygen2/issues/1632)) and no
  longer depends on purrr, stringr, or stringi. As a result, no package
  in the devtools constellation depends on stringr, which means you no
  longer need stringi, making it a bit easier to install in constrained
  Linux environments.
- All generated links now share the same style and code path. This will
  produce some minor differences when you re-document, but links will be
  more consistent overall
  ([\#1792](https://github.com/r-lib/roxygen2/issues/1792)).
- roxygen2 options can now be set using `Config/roxygen2/` fields in
  `DESCRIPTION` (e.g. `Config/roxygen2/markdown: TRUE`) instead of the
  `Roxygen` field. The old `Roxygen` field is still supported.
  Similarly, the roxygen2 version is now stored in
  `Config/roxygen2/version` instead of `RoxygenNote`
  ([\#1328](https://github.com/r-lib/roxygen2/issues/1328)). roxygen2
  will migrate this automatically the next time you document.
- [`needs_roxygenize()`](https://roxygen2.r-lib.org/dev/reference/needs_roxygenize.md)
  provides a lightweight check that man pages are up-to-date by
  comparing modification times of `.Rd` files with their source files
  ([\#1411](https://github.com/r-lib/roxygen2/issues/1411)).
- [`roxygenize()`](https://roxygen2.r-lib.org/dev/reference/roxygenize.md)
  is no longer very slow when the package contains large non-function
  objects like datasets
  ([\#1720](https://github.com/r-lib/roxygen2/issues/1720)).
- `vignette("rd-other")` has been split into individual vignettes:
  [`vignette("rd-datasets")`](https://roxygen2.r-lib.org/dev/articles/rd-datasets.md),
  [`vignette("rd-packages")`](https://roxygen2.r-lib.org/dev/articles/rd-packages.md),
  [`vignette("rd-S3")`](https://roxygen2.r-lib.org/dev/articles/rd-S3.md),
  [`vignette("rd-S4")`](https://roxygen2.r-lib.org/dev/articles/rd-S4.md),
  and
  [`vignette("rd-R6")`](https://roxygen2.r-lib.org/dev/articles/rd-R6.md).
  `vignette("rd")` has been renamed to
  [`vignette("rd-functions")`](https://roxygen2.r-lib.org/dev/articles/rd-functions.md),
  and its basics section has been moved to
  [`vignette("roxygen2")`](https://roxygen2.r-lib.org/dev/articles/roxygen2.md).

### Markdown improvements

- `` `Rd expr` `` inline code now generates
  `\Sexpr[stage=render,results=rd]{expr}`, providing a convenient syntax
  for evaluating R code at documentation render time
  ([\#1214](https://github.com/r-lib/roxygen2/issues/1214)).
- Indented bullet lists in `@param` and other two-part tags are no
  longer incorrectly nested
  ([\#1102](https://github.com/r-lib/roxygen2/issues/1102)).
- Horizontal rules (e.g. `----`) now generate a clear warning instead of
  an internal error about an unknown `thematic_break` XML node
  ([\#1707](https://github.com/r-lib/roxygen2/issues/1707)).
- Inline R code (`` `r expr` ``) in non-indented list continuation lines
  no longer causes an error
  ([\#1651](https://github.com/r-lib/roxygen2/issues/1651)).
- Link text now supports non-code markup like bold and italic,
  e.g. `[*italic text*][func]` generates
  `\link[=func]{\emph{italic text}}`, matching the markup support added
  to `\link` in R 4.5.0.
- Links now do a better job of resolving package names, and the process
  is cached for better performance
  ([\#1724](https://github.com/r-lib/roxygen2/issues/1724)); infix
  operators (e.g. `[%in%]`) can now be linked
  ([\#1728](https://github.com/r-lib/roxygen2/issues/1728)); custom link
  text is better preserved
  ([\#1662](https://github.com/r-lib/roxygen2/issues/1662)); and base
  packages are included when reporting ambiguous functions
  ([\#1725](https://github.com/r-lib/roxygen2/issues/1725)). Links to
  external packages now use the topic alias instead of the Rd file name
  as the anchor, which fixes “Non-topic package-anchored link(s)” notes
  from `R CMD check`
  ([\#1709](https://github.com/r-lib/roxygen2/issues/1709)).

### Data/value docs

- Documenting values (e.g. `x <- 1:10`) no longer adds `\docType{data}`,
  `\keyword{datasets}`, or a `\format{}` section
  ([\#1666](https://github.com/r-lib/roxygen2/issues/1666)). To document
  a dataset, use the approach introduced in 2013: place a roxygen block
  above a string that names the dataset (e.g. `"diamonds"`).
- The automatic usage for a data object now includes
  [`data()`](https://rdrr.io/r/utils/data.html) when the package doesn’t
  have `LazyData: true` in its `DESCRIPTION`
  ([\#1425](https://github.com/r-lib/roxygen2/issues/1425)).
- [`object_format()`](https://roxygen2.r-lib.org/dev/reference/object_format.md)
  now escapes braces in class names, fixing broken Rd output for data
  objects with class `{` (like `quote({})`)
  ([\#1744](https://github.com/r-lib/roxygen2/issues/1744)).

### Package docs

- DOIs containing percent-encoded characters (e.g. `%3C`) in
  `DESCRIPTION` no longer generate invalid Rd
  ([\#1321](https://github.com/r-lib/roxygen2/issues/1321)).
- Multiple comments in the `comment` argument of
  [`person()`](https://rdrr.io/r/utils/person.html) in `Authors@R` are
  now handled correctly
  ([\#1746](https://github.com/r-lib/roxygen2/issues/1746)).
- Multiple email addresses in `Authors@R` now generate separate
  `\email{}` tags
  ([\#1689](https://github.com/r-lib/roxygen2/issues/1689)).
- People with both `"aut"` and `"cre"` roles are now listed in both the
  Maintainer and Authors sections
  ([\#1588](https://github.com/r-lib/roxygen2/issues/1588)).
- Only values that look like URLs in the `URL` field of `DESCRIPTION`
  are wrapped in `\url{}`
  ([\#1420](https://github.com/r-lib/roxygen2/issues/1420)).
- The package logo now prefers `logo.svg` over `logo.png` when both are
  available ([\#1640](https://github.com/r-lib/roxygen2/issues/1640)).

### S3

- [`vignette("rd-S3")`](https://roxygen2.r-lib.org/dev/articles/rd-S3.md)
  now includes improved advice for documenting S3 generics, classes, and
  methods, including how to use the new
  [doclisting](https://doclisting.r-lib.org/) package to automatically
  list methods for a generic
  ([\#1513](https://github.com/r-lib/roxygen2/issues/1513)).
- Methods of [`all.equal()`](https://rdrr.io/r/base/all.equal.html)
  (e.g. `all.equal.numeric`) are no longer incorrectly identified as
  methods of [`all()`](https://rdrr.io/r/base/all.html)
  ([\#1587](https://github.com/r-lib/roxygen2/issues/1587)).
- The warning about undocumented methods no longer errors when the
  function lacks a srcref, e.g. because a debugger breakpoint is set
  ([\#1589](https://github.com/r-lib/roxygen2/issues/1589),
  [\#1710](https://github.com/r-lib/roxygen2/issues/1710)).
- The warning about undocumented methods no longer incorrectly flags S4
  methods of S3 generics as unexported
  ([\#1715](https://github.com/r-lib/roxygen2/issues/1715)).

### R6 docs

There are two new ways to document methods outside of the class
definition. Methods added via `$set()` can now be documented with a
roxygen block placed directly above the `$set()` call
([\#931](https://github.com/r-lib/roxygen2/issues/931)).
`@R6method Class$method` lets you document R6 methods anywhere, for
cases where they are generated in a way that roxygen2 doesn’t currently
recognize ([\#991](https://github.com/r-lib/roxygen2/issues/991)).

You can also suppress documentation for individual fields and methods:
`@noRd` before an R6 method suppresses its documentation, and
`@field name NULL` suppresses documentation for a field or active
binding ([\#1067](https://github.com/r-lib/roxygen2/issues/1067)).

Classes now inherit more from their parents
([\#996](https://github.com/r-lib/roxygen2/issues/996)):

- Methods automatically inherit parameter documentation from overridden
  superclass methods.
- Fields and active bindings inherit documentation from superclasses.

There were also a large number of bug fixes and minor improvements:

- Inherited method links now only link to parent classes that have
  documentation, preventing broken links to undocumented parents
  ([\#963](https://github.com/r-lib/roxygen2/issues/963),
  [\#1155](https://github.com/r-lib/roxygen2/issues/1155)).
- R6 classes with only active bindings and `cloneable = FALSE` no longer
  error during documentation
  ([\#1610](https://github.com/r-lib/roxygen2/issues/1610)).
- R6 method examples shown in method subsections now strip `\dontrun{}`,
  `\donttest{}`, and `\dontshow{}` wrappers, since these Rd macros are
  not interpreted inside `\preformatted{}` blocks
  ([\#1072](https://github.com/r-lib/roxygen2/issues/1072)).
- The “Super classes” section now omits the `pkg::` prefix for parent
  classes from the same package, making the inheritance chain easier to
  read ([\#1567](https://github.com/r-lib/roxygen2/issues/1567)).
- Method usage now shows `ClassName$new(args)` for constructors and
  `obj$method(args)` for other methods, making it clearer how each
  method is actually called
  ([\#1026](https://github.com/r-lib/roxygen2/issues/1026)).
- `@description` and `@details` for R6 methods now support markdown
  headings ([\#1647](https://github.com/r-lib/roxygen2/issues/1647)).
- `@example` (singular, with a file path) now works correctly in R6
  class documentation
  ([\#1158](https://github.com/r-lib/roxygen2/issues/1158)).
- `@field` with comma-separated names
  (e.g. `@field var_1,var_2 description`) no longer produces spurious
  warnings about undocumented active bindings or fields
  ([\#1600](https://github.com/r-lib/roxygen2/issues/1600)).
- `@returns` now works as a method-level tag in R6 classes, just like
  `@return` ([\#1148](https://github.com/r-lib/roxygen2/issues/1148)).
- `initialize()` method parameters now automatically inherit
  documentation from `@field` tags with the same name, so you don’t need
  to duplicate descriptions. Explicit `@param` tags still take
  precedence ([\#1004](https://github.com/r-lib/roxygen2/issues/1004)).

### S7 docs

Added initial support for S7 classes, generics, and methods
([\#1484](https://github.com/r-lib/roxygen2/issues/1484)):

- S7 generics are documented like regular functions.
- S7 classes are documented like regular functions, but you can use
  `@prop` to document additional properties that are not constructor
  parameters. If multiple classes share one page, use
  `@prop ClassName@prop_name description` to group properties by class.
- S7 methods registered with `method(generic, class) <- fn` are detected
  automatically and generate usage of the form
  `## S7 method for class <ClassName>`.

See
[`vignette("rd-S7")`](https://roxygen2.r-lib.org/dev/articles/rd-S7.md)
for best practices.

### Individual tags

- Tags that expect single-line input now warn when they span multiple
  lines, catching a common class of mistake. Affected tags: `@aliases`,
  `@concept`, `@encoding`, `@exportClass`, `@exportMethod`,
  `@exportPattern`, `@exportS3Method`, `@importFrom`,
  `@importClassesFrom`, `@importMethodsFrom`, `@include`, `@includeRmd`,
  `@inheritDotParams`, `@inheritParams`, `@inheritSection`, `@keywords`,
  `@method`, `@name`, `@order`, `@rdname`, `@S3method`, `@template`, and
  `@useDynLib` ([\#1642](https://github.com/r-lib/roxygen2/issues/1642),
  [\#1688](https://github.com/r-lib/roxygen2/issues/1688)). This may
  break some existing usage, but it prevents a wide range of otherwise
  silent errors.
- Reexported functions now display with `()` appended (e.g. `fun()`
  instead of `fun`) on the reexports page, except for infix operators
  like `%>%` ([\#1222](https://github.com/r-lib/roxygen2/issues/1222)).
  They also use the modern (\>= 4.1.0) linking style.
- `@description` no longer errors when the markdown text starts with a
  heading ([\#1705](https://github.com/r-lib/roxygen2/issues/1705)).
- `@examples` no longer warns about unmatched braces inside raw strings,
  or inside strings within R comments, e.g. `# '{greeting}'`
  ([\#1492](https://github.com/r-lib/roxygen2/issues/1492)).
- `@examplesIf` now warns if there is no example code after the
  condition ([\#1695](https://github.com/r-lib/roxygen2/issues/1695)).
- `@family` tags no longer generate duplicate “See also” entries when
  multiple blocks share the same `@rdname`
  ([\#1530](https://github.com/r-lib/roxygen2/issues/1530)), and no
  longer add a trailing space after the colon in the default family
  prefix ([\#1628](https://github.com/r-lib/roxygen2/issues/1628)).
  Custom `rd_family_title` values now automatically get a colon appended
  if they don’t already end with one
  ([\#1656](https://github.com/r-lib/roxygen2/issues/1656)).
- `@inheritDotParams` generates an informative warning when the source
  function can’t be found, instead of a cryptic error
  ([\#1602](https://github.com/r-lib/roxygen2/issues/1602)). It also
  warns and produces no output when there are no parameters to inherit,
  instead of generating an empty `\describe` block that causes HTML
  validation warnings
  ([\#1671](https://github.com/r-lib/roxygen2/issues/1671)).
- `@inheritDotParams` now uses documented parameters rather than
  formals, so it works the same way as `@inheritParams`
  ([\#1840](https://github.com/r-lib/roxygen2/issues/1840)). This may
  introduce new false positives (replacing the old approach’s false
  negatives), which you can prevent by explicitly listing the argument
  names to inherit.
- `@inheritDotParams` now correctly matches parameters documented with a
  dot-prefixed alias (e.g. `.by, by`) whose formal argument lacks the
  dot (e.g. `by`), as is common in the tidyverse
  ([\#1826](https://github.com/r-lib/roxygen2/issues/1826)).
- `@inheritParams` now supports argument filtering using the same syntax
  as `@inheritDotParams`. For example, `@inheritParams foo x y` inherits
  only `x` and `y`, and `@inheritParams foo -z` inherits everything
  except `z` ([\#1849](https://github.com/r-lib/roxygen2/issues/1849)).
- `@inheritParams` now correctly inherits parameters that are documented
  together with `\dots` using comma-separated names,
  e.g. `@param b,\dots description`
  ([\#1718](https://github.com/r-lib/roxygen2/issues/1718)).
- `@inheritParams` now correctly updates `\linkS4class{}` links when
  inheriting parameter documentation from other packages, converting
  them to absolute links
  ([\#1634](https://github.com/r-lib/roxygen2/issues/1634)).
- `@param` (and other two-part tags) now correctly handles
  backtick-quoted names that contain spaces,
  e.g. `` @param `arg 1` description ``
  ([\#1696](https://github.com/r-lib/roxygen2/issues/1696)).
- [`tag_words_line()`](https://roxygen2.r-lib.org/dev/reference/tag_parsers.md)
  is deprecated in favor of
  [`tag_words()`](https://roxygen2.r-lib.org/dev/reference/tag_parsers.md),
  which now checks for single-line content by default. Use
  `tag_words(x, multiline = TRUE)` or `tag_value(x, multiline = TRUE)`
  if your tag legitimately spans multiple lines.

## roxygen2 7.3.3

CRAN release: 2025-09-03

- Package documentation now converts ROR IDs into a useful link
  ([\#1698](https://github.com/r-lib/roxygen2/issues/1698),
  [@maelle](https://github.com/maelle)).

- The check for unexported S3 methods was improved, so it does not hang
  any more if a largish data object is in the package
  ([\#1593](https://github.com/r-lib/roxygen2/issues/1593),
  [@jranke](https://github.com/jranke)).

- Custom [`@family`
  titles](https://roxygen2.r-lib.org/articles/index-crossref.html) now
  support Markdown syntax
  ([\#1608](https://github.com/r-lib/roxygen2/issues/1608),
  [@salim-b](https://github.com/salim-b)).

- Unqualified markdown links to topics in external packages are now
  automatically resolved
  ([\#1612](https://github.com/r-lib/roxygen2/issues/1612)).

- `@examplesIf` always uses
  [`withAutoprint()`](https://rdrr.io/r/base/source.html)
  ([@MichaelChirico](https://github.com/MichaelChirico),
  [\#1581](https://github.com/r-lib/roxygen2/issues/1581)). The raw Rd
  will be cleaner, but such examples will now only run under R\>=3.4.0
  (2017).

## roxygen2 7.3.2

CRAN release: 2024-06-28

- `@includeRmd` now additionally sets `options(cli.hyperlink = FALSE)`
  to make code run in included `.Rmd`s even more consistent across
  sessions ([\#1620](https://github.com/r-lib/roxygen2/issues/1620)).

## roxygen2 7.3.1

CRAN release: 2024-01-22

- S3 method export warning no longer fails if class contains `{` or `}`
  ([\#1575](https://github.com/r-lib/roxygen2/issues/1575)).

- `@family` lists are now ordered more carefully, “foo1” comes after
  “foo” ([\#1563](https://github.com/r-lib/roxygen2/issues/1563),
  [@krlmlr](https://github.com/krlmlr)).

- `@importFrom` works again for quoted non-syntactic names, e.g.
  `@importFrom magrittr "%>%"` or `` @importFrom rlang `:=` ``
  ([\#1570](https://github.com/r-lib/roxygen2/issues/1570),
  [@MichaelChirico](https://github.com/MichaelChirico)). The unquoted
  form `@importFrom magrittr %>%` continues to work. Relatedly,
  `@importFrom` directives matching no known functions
  (e.g. `@importFrom utils plot pdf`) produce valid NAMESPACE files
  again.

- Multi-line `@rawNamespace` no longer break re-runs of
  [`namespace_roclet()`](https://roxygen2.r-lib.org/dev/reference/namespace_roclet.md)
  ([\#1572](https://github.com/r-lib/roxygen2/issues/1572),
  [@MichaelChirico](https://github.com/MichaelChirico)).

## roxygen2 7.3.0

CRAN release: 2024-01-11

### New features

- `@docType package` now works more like documenting `"_PACKAGE"`,
  creating a `{packagename}-package` alias and clearly suggesting that
  you should switch to `"_PACKAGE"` instead
  ([\#1491](https://github.com/r-lib/roxygen2/issues/1491)).

- `_PACKAGE` will no longer generate an alias for your package name if a
  function of the same name exists
  ([\#1160](https://github.com/r-lib/roxygen2/issues/1160)).

- The NAMESPACE roclet now reports if you have S3 methods that are
  missing an `@export` tag. All S3 methods need to be `@export`ed (which
  confusingly really registers the method) even if the generic is not.
  This avoids rare, but hard to debug, problems
  ([\#1175](https://github.com/r-lib/roxygen2/issues/1175)). You can
  suppress the warning with `@exportS3Method NULL`
  ([\#1550](https://github.com/r-lib/roxygen2/issues/1550)).

- The `NAMESPACE` roclet once again regenerates imports *before* loading
  package code and parsing roxygen blocks. This has been the goal for a
  long time ([\#372](https://github.com/r-lib/roxygen2/issues/372)), but
  we accidentally broke it when adding support for code execution in
  markdown blocks. This resolves a family of problems where you somehow
  bork your `NAMESPACE` and can’t easily get out of it because you can’t
  re-document the package because your code doesn’t reload.

### Minor improvements and bug fixes

- If you document a function from another package it is automatically
  imported. Additionally, if you set `@rdname` or `@name` you can opt
  out of the default `reexports` topic generation and provide your own
  docs ([\#1408](https://github.com/r-lib/roxygen2/issues/1408)).

- Generate correct usage for S4 methods with non-syntactic class names.

- The `ROXYGEN_PKG` env var provides the name of the package being
  documented ([\#1517](https://github.com/r-lib/roxygen2/issues/1517)).

- `@describeIn foo` now suggests that you might want `@rdname` instead
  ([\#1493](https://github.com/r-lib/roxygen2/issues/1493)). It also
  gives a more informative warning if you use it with an unsupported
  type ([\#1490](https://github.com/r-lib/roxygen2/issues/1490)).

- In `DESCRIPTION`, URLs containing escapes in `URL` and `BugReports`
  are now correctly handled
  ([@HenningLorenzen-ext-bayer](https://github.com/HenningLorenzen-ext-bayer),
  [\#1415](https://github.com/r-lib/roxygen2/issues/1415)). Authors can
  now have multiple email addresses
  ([@jmbarbone](https://github.com/jmbarbone),
  [\#1487](https://github.com/r-lib/roxygen2/issues/1487)).

- [`escape_examples()`](https://roxygen2.r-lib.org/dev/reference/escape_examples.md)
  is now exported
  ([\#1450](https://github.com/r-lib/roxygen2/issues/1450)).

- `@exportS3Method` provides the needed metadata to generate correct
  usage for S3 methods, just like `@method`
  ([\#1202](https://github.com/r-lib/roxygen2/issues/1202)).

- [`is_s3_generic()`](https://roxygen2.r-lib.org/dev/reference/is_s3_generic.md)
  now ignores non-function objects when looking for a candidate
  function. I believe this is closer to how R operates.

- `@import` and friends are now ignored if they try to import from the
  package being documented. This is useful to add self-dependencies in
  standalone files meant to be used in other packages
  (r-lib/usethis#1853).

- `@importFrom` throws a friendlier error if you try and import a
  non-existing functions
  ([@MichaelChirico](https://github.com/MichaelChirico),
  [\#1409](https://github.com/r-lib/roxygen2/issues/1409)).

- `@include` now gives an informative warning if you use a path that
  doesn’t exist
  ([\#1497](https://github.com/r-lib/roxygen2/issues/1497)).

- `@inherit` can now also inherit from `@format`
  ([\#1293](https://github.com/r-lib/roxygen2/issues/1293)).

## roxygen2 7.2.3

CRAN release: 2022-12-08

- roxygen2 now supports HTML blocks in markdown. They are only included
  in the HTML manual. They can also be produced as the output of code
  chunks.

- Improved support for RStudio IDE.

## roxygen2 7.2.2

CRAN release: 2022-11-11

- `@includeRmd` calls `local_reproducible_output()` to make code run in
  included `.Rmd`s more consistent with other sources
  ([\#1431](https://github.com/r-lib/roxygen2/issues/1431)).

- Fix duplicated argument in
  [`roxy_block()`](https://roxygen2.r-lib.org/dev/reference/roxy_block.md)
  to avoid CRAN removal.

## roxygen2 7.2.1

CRAN release: 2022-07-18

### Tags

- All built-in tags are now documented so that you can do (e.g.)
  [`?"@param"`](https://roxygen2.r-lib.org/dev/reference/tags-rd-functions.md)
  to get a basic description of `@param` and a pointer where to learn
  more ([\#1165](https://github.com/r-lib/roxygen2/issues/1165)). This
  is powered by a new
  [`tags_list()`](https://roxygen2.r-lib.org/dev/reference/tags_list.md)
  lists all tags defined by roxygen2 and
  [`tags_metadata()`](https://roxygen2.r-lib.org/dev/reference/tags_list.md)
  provides some useful information about them for use by (e.g.) IDEs
  ([\#1375](https://github.com/r-lib/roxygen2/issues/1375)).

- `@describeIn` can now be used to combine more types of functions
  (generics, methods and other functions) into a single topic. The
  resulting section organises the functions by type
  ([\#1181](https://github.com/r-lib/roxygen2/issues/1181)) and displays
  methods like function calls. Methods are recognized only if they
  extend the generic in the destination,or if the destination can
  heuristically be identified as a constructor.

- Code evaluated in inline markdown code chunks and `@eval`/`@evalRd`/
  `@evalNamespace` is now evaluated in an environment designed to be
  more reproducible and to suppress output that won’t work in Rd
  (e.g. turning off colour and unicode support in cli)
  ([\#1351](https://github.com/r-lib/roxygen2/issues/1351)). They now
  also set knitr options `comment = #>`
  ([\#1380](https://github.com/r-lib/roxygen2/issues/1380)) and
  `collapse = TRUE`
  ([\#1376](https://github.com/r-lib/roxygen2/issues/1376)).

- `@export` will now export both the class and constructor function when
  applied to expressions like `foo <- setClass("foo")`
  ([\#1216](https://github.com/r-lib/roxygen2/issues/1216)).

- `@includeRmd` now gives better feedback when it fails
  ([\#1089](https://github.com/r-lib/roxygen2/issues/1089)).

### (R)markdown

- New `knitr_chunk_options` option (in the `Roxygen` entry of
  `DESCRIPTION` or in `man/roxygen/meta.R`) is added to the knitr chunk
  options that roxygen2 uses for markdown code blocks and inline code
  ([\#1390](https://github.com/r-lib/roxygen2/issues/1390)).

- PDF figures are only included the PDF manual, and SVG figures are only
  included in the HTML manual
  ([\#1399](https://github.com/r-lib/roxygen2/issues/1399)).

- You can now use alternative knitr engines in markdown code blocks
  ([\#1149](https://github.com/r-lib/roxygen2/issues/1149)).

- Generated HTML for code blocks never includes “NA” for language
  ([\#1251](https://github.com/r-lib/roxygen2/issues/1251)).

- Using a level 1 heading in the wrong tag now gives a more useful
  warning ([\#1374](https://github.com/r-lib/roxygen2/issues/1374)).

- Fix bug interpolating the results of indented inline RMarkdown
  ([\#1353](https://github.com/r-lib/roxygen2/issues/1353)).

### Other

- If you have a daily build of RStudio, the lists of changed Rd files
  are now clickable so you can immediately see the rendered development
  documentation
  ([\#1354](https://github.com/r-lib/roxygen2/issues/1354)).

- R6 documentation no longer shows inherited methods if there aren’t any
  ([\#1371](https://github.com/r-lib/roxygen2/issues/1371)), and only
  links to superclass docs if they’re actually available
  ([\#1236](https://github.com/r-lib/roxygen2/issues/1236)).

- Automated usage no longer mangles nbsp in default arguments
  ([\#1342](https://github.com/r-lib/roxygen2/issues/1342)).

## roxygen2 7.2.0

CRAN release: 2022-05-13

### New features

- The NAMESPACE roclet now preserves all existing non-import directives
  during it’s first pre-processing pass. This eliminates the “NAMESPACE
  has changed” messages and reduces the incidence of namespace borking
  ([\#1254](https://github.com/r-lib/roxygen2/issues/1254)).

- `@inheritParams` now only inherits exact multiparameter matches, so if
  you’re inheriting from a function with `@param x,y` you’ll only get
  the parameter documentation if your function needs docs for both x and
  y ([\#950](https://github.com/r-lib/roxygen2/issues/950)).

- All warning messages have been reviewed to be more informative and
  actionable ([\#1317](https://github.com/r-lib/roxygen2/issues/1317)).
  `@title` now checks for multiple paragraphs. `@export` gives a more
  informative warning if it contains too many lines.
  ([\#1074](https://github.com/r-lib/roxygen2/issues/1074)). All tags
  warn now if only provide whitespace
  ([\#1228](https://github.com/r-lib/roxygen2/issues/1228)), and
  problems with the first tag in each block are reported with the
  correct line number
  ([\#1235](https://github.com/r-lib/roxygen2/issues/1235)).

- If you have a daily build of RStudio, roxygen2 warnings will now
  include a clickable hyperlink that will take you directly to the
  problem ([\#1323](https://github.com/r-lib/roxygen2/issues/1323)).
  This technology is under active development across the IDE and the cli
  package but is extremely exciting.

### Minor improvements and bug fixes

- roxygen2 can once again read UTF-8 paths on windows
  ([\#1277](https://github.com/r-lib/roxygen2/issues/1277)).

- `@author`s are de-duplicated in merged documentation
  ([@DanChaltiel](https://github.com/DanChaltiel),
  [\#1333](https://github.com/r-lib/roxygen2/issues/1333)).

- `@exportS3Method pkg::generic` now works when `pkg::generic` isn’t
  imported by your package
  ([\#1085](https://github.com/r-lib/roxygen2/issues/1085)).

- `@includeRmd` is now adapted to change in rmarkdown 2.12 regarding
  math support in `github_document()`
  ([\#1304](https://github.com/r-lib/roxygen2/issues/1304)).

- `@inherit` and friends perform less aggressive link tweaking,
  eliminating many spurious warnings. Additionally, when you do get a
  warning, you’ll now always learn which topic it’s coming from
  ([\#1135](https://github.com/r-lib/roxygen2/issues/1135)). Inherited
  `\ifelse{}{}{}` tags are now inserted correctly (without additional
  [`{}`](https://rdrr.io/r/base/Paren.html))
  ([\#1062](https://github.com/r-lib/roxygen2/issues/1062)).

- `@inherit` now supports inheriting “Notes” with
  `@inherit pkg::fun note` ([@pat-s](https://github.com/pat-s),
  [\#1218](https://github.com/r-lib/roxygen2/issues/1218))

- Automatic `@usage` now correctly wraps arguments containing
  syntactically significant whitespace (e.g anonymous functions)
  ([\#1281](https://github.com/r-lib/roxygen2/issues/1281)) and
  non-syntactic values surrounded by backticks
  ([\#1257](https://github.com/r-lib/roxygen2/issues/1257)).

- Markdown:

  - Code blocks are always wrapped in `<div class="sourceCode">` even if
    the language is unknown
    ([\#1234](https://github.com/r-lib/roxygen2/issues/1234)).

  - Links with markup (e.g. `` [foo `bar`][target] ``) now cause an
    informative warning instead of generating invalid Rd.

  - Curly braces in links are now escaped
    ([\#1259](https://github.com/r-lib/roxygen2/issues/1259)).

  - Inline R code is now powered by knitr. Where available, (knit) print
    methods are applied
    ([\#1179](https://github.com/r-lib/roxygen2/issues/1179)). This
    change alters outputs and brings roxygen in line with console and R
    markdown behavior. `x <- "foo"` no longer inserts anything into the
    resulting documentation, but `x <- "foo"; x` will. This also means
    that returning a character vector will insert commas between
    components, not newlines.

- roxygen2 no longer generates invalid HTML
  ([\#1290](https://github.com/r-lib/roxygen2/issues/1290)).

- DOIs, arXiv links, and urls in the `Description` field of the
  `DESCRIPTION` are now converted to the appropriate Rd markup
  ([@dieghernan](https://github.com/dieghernan),
  [\#1265](https://github.com/r-lib/roxygen2/issues/1265),
  [\#1164](https://github.com/r-lib/roxygen2/issues/1164)). DOIs in the
  `URL` field of the `DESCRIPTION` are now converted to Rd’s special
  `\doi{}` tag ([@ThierryO](https://github.com/ThierryO),
  [\#1296](https://github.com/r-lib/roxygen2/issues/1296)).

## roxygen2 7.1.2

CRAN release: 2021-09-08

- The new `@examplesIf` tag can be used to create conditional examples.
  These examples only run if a specified condition holds
  ([\#962](https://github.com/r-lib/roxygen2/issues/962)).

- roxygen2 is now licensed as MIT
  ([\#1163](https://github.com/r-lib/roxygen2/issues/1163)).

- Bug fix for upcoming stringr 2.0.0 release.

- Code blocks with language now add `sourceCode` to the generated div;
  this makes syntax highlighting more consistent across
  downlit/pandoc/knitr/roxygen2.

- Percent signs in markdown link targets,
  e.g. `[text](https://foo/ba%20r)` are now handled correctly
  ([\#1209](https://github.com/r-lib/roxygen2/issues/1209)).

## roxygen2 7.1.1

CRAN release: 2020-06-27

- When processing cross package markdown links (e.g. `[pkg::fun()]`),
  roxygen2 now looks up the file it needs to link to, instead of linking
  to the topic, to avoid “Non-file package-anchored links” `R CMD check`
  warnings.

- R6 methods and re-exported functions are always sorted in the C
  locale; this ensures they’re always sorted the same way in every
  environment ([\#1077](https://github.com/r-lib/roxygen2/issues/1077)).

- roxygen2 now supports inline markdown code and code chunks inside Rd
  tags. In particular in `\out{}`
  ([\#1115](https://github.com/r-lib/roxygen2/issues/1115)).

## roxygen2 7.1.0

CRAN release: 2020-03-11

### New features

- roxygen2 now supports inline markdown code and also code chunks, using
  the same notation as the knitr package. For example:

  ``` r

  #' This manual was generated at: `r Sys.time()`.
  #' ...
  #' `mtcars` is a data frame with `r ncol(mtcars)` columns, here
  #' is a summary of them:
  #'
  #' ```{r}
  #' summary(mtcars)
  #' ```
  ```

  See
  [`vignette("rd-formatting")`](https://roxygen2.r-lib.org/dev/articles/rd-formatting.md)
  for details.

- roxygen2 now keeps using Windows (CR LF) line endings for files that
  already have CR LF line endings, and uses LF for new files
  ([\#989](https://github.com/r-lib/roxygen2/issues/989)).

### Minor improvements and bug fixes

- Auto-generated package documentation can now handle author ORCID
  comments containing full url
  ([\#1040](https://github.com/r-lib/roxygen2/issues/1040)).

- Hyperlinks to R6 methods are also added in the PDF manual
  ([\#1006](https://github.com/r-lib/roxygen2/issues/1006)).

- Empty annotations (alternate text) for figures added via markdown are
  now omitted. This caused issues when generating pkgdown web sites
  ([\#1051](https://github.com/r-lib/roxygen2/issues/1051)).

- Roxygen metadata can now have a `packages` element, giving a character
  vector of package names to load. This makes it easier to use extension
  package that provide new tags for existing roclets
  ([\#1013](https://github.com/r-lib/roxygen2/issues/1013)). See
  [`?load_options`](https://roxygen2.r-lib.org/dev/reference/load_options.md)
  for more details.

  ``` yaml
  Roxygen: list(markdown = TRUE, packages = "roxygenlabs")
  ```

- `@evalNamespace()` works again
  ([\#1022](https://github.com/r-lib/roxygen2/issues/1022)).

- `@description NULL` and `@details NULL` no longer fail; instead, these
  tags are ignored, except for `@description NULL` in package level
  documentation, where it can be used to suppress the auto-generated
  Description section
  ([\#1008](https://github.com/r-lib/roxygen2/issues/1008)).

- Multiple `@format` tags are now combined
  ([\#1015](https://github.com/r-lib/roxygen2/issues/1015)).

- The warning for `@section` titles spanning multiple lines now includes
  a hint that you’re missing a colon
  ([@maelle](https://github.com/maelle),
  [\#994](https://github.com/r-lib/roxygen2/issues/994)).

- Can now document objects created with
  [`delayedAssign()`](https://rdrr.io/r/base/delayedAssign.html) by
  forcing evaluation at documentation time
  ([\#1041](https://github.com/r-lib/roxygen2/issues/1041))

## roxygen2 7.0.2

CRAN release: 2019-12-02

- `\example{}` escaping has been improved (again!) so that special
  escapes within strings are correctly escaped
  ([\#990](https://github.com/r-lib/roxygen2/issues/990)).

## roxygen2 7.0.1

CRAN release: 2019-11-22

- `@includeRmd` has now an optional second argument, the top level
  section the included file will go to. It defaults to the details
  section ([\#970](https://github.com/r-lib/roxygen2/issues/970)). Code
  chunks are now evaluated in a child of the global environment
  ([\#972](https://github.com/r-lib/roxygen2/issues/972)).

- `@inheritParams` does a better job of munging links.

  Links of the form `\link[=topic]{text}` are now automatically
  converted to `\link[pkg:topic]{text}` when inherited from other
  packages ([\#979](https://github.com/r-lib/roxygen2/issues/979)).

  Internal `has_topic()` helper has a better implementation; this means
  that links should no longer be munged unnecessarily
  ([\#973](https://github.com/r-lib/roxygen2/issues/973)).

- `\example{}` escaping has been considerably simplified
  ([\#967](https://github.com/r-lib/roxygen2/issues/967)), and is now
  documented in `escape_example()`.

- In `\usage{}`, S3/S4 methods are no longer double-escaped
  ([\#976](https://github.com/r-lib/roxygen2/issues/976)).

- Markdown tables with cells that contain multiple elements (e.g. text
  and code) are now rendered correctly
  ([\#985](https://github.com/r-lib/roxygen2/issues/985)).

- Markdown code blocks containing operators and other special syntax
  (e.g. `function`, `if`, `+`) now converted to `\code{}` not `\verb{}`
  ([\#971](https://github.com/r-lib/roxygen2/issues/971)).

## roxygen2 7.0.0

CRAN release: 2019-11-12

### New features

#### New tags

- `@includeRmd {path.Rmd}` converts an `.Rmd`/`.md` file to `.Rd` and
  includes it in the manual page. This allows sharing text between
  vignettes, `README.Rmd`, and the documentation. See
  [`vignette("rd-functions")`](https://roxygen2.r-lib.org/dev/articles/rd-functions.md)
  for details ([\#902](https://github.com/r-lib/roxygen2/issues/902)).

- `@order {n}` tag controls the order in which blocks are processed. You
  can use it to override the usual ordering which proceeds from the top
  of each file to the bottom. `@order 1` will be processed before
  `@order 2`, and before any blocks that don’t have an explicit order
  set ([\#863](https://github.com/r-lib/roxygen2/issues/863)).

- `@exportS3Method` tag allows you to generate `S3method()` namespace
  directives (note the different in capitalisation)
  ([\#796](https://github.com/r-lib/roxygen2/issues/796)). Its primary
  use is for “delayed” method registration, which allows you to define
  methods for generics found in suggested packages (available in R 3.6
  and greater). For example,

  ``` r

  #' @exportS3Method package::generic
  generic.foo <- function(x, ...) {

  }
  ```

  will generate

      S3method(package::generic, foo)

  (See
  [`vctrs::s3_register()`](https://vctrs.r-lib.org/reference/s3_register.html)
  you need a version that works for earlier versions of R).

  It also has a two argument form allows you generate arbitrary
  `S3method()` directives:

  ``` r

  #' @exportS3Method generic class
  NULL
  ```

      S3method(generic, class)

- New `@returns` is an alias for `@return`
  ([\#952](https://github.com/r-lib/roxygen2/issues/952)).

#### R6

roxygen2 can now document R6 classes
([\#922](https://github.com/r-lib/roxygen2/issues/922)). See
[`vignette("rd-R6")`](https://roxygen2.r-lib.org/dev/articles/rd-R6.md)
for details.

#### Markdown improvements

- Rd comments (`%`) are now automatically escaped. You will need to
  replace any existing uses of `\%` with `%`
  ([\#879](https://github.com/r-lib/roxygen2/issues/879)).

- Markdown headings are supported in tags like `@description`,
  `@details`, and `@return`
  ([\#907](https://github.com/r-lib/roxygen2/issues/907),
  [\#908](https://github.com/r-lib/roxygen2/issues/908)). Level 1
  headings create a new top-level `\section{}`. Level 2 headings and
  below create nested `\subsections{}`.

- Markdown tables are converted to a `\tabular{}` macro
  ([\#290](https://github.com/r-lib/roxygen2/issues/290)). roxygen2
  supports the [GFM table
  syntax](https://github.github.com/gfm/#tables-extension-) which looks
  like this:

  ``` md
  | foo | bar |
  | --- | --- |
  | baz | bim |
  ```

- Markdown code (`` `foofy` ``) is converted to to either `\code{}` or
  `\verb{}`, depending on whether it not it parses as R code. This
  better matches the description of `\code{}` and `\verb{}` macros,
  solves a certain class of escaping problems, and should make it easier
  to include arbitrary “code” snippets in documentation without causing
  Rd failures ([\#654](https://github.com/r-lib/roxygen2/issues/654)).

- Markdown links can now contain formatting, e.g. `[*mean*][mean]` will
  now generate `\link[=mean]{\emph{mean}}`.

- Use of unsupported markdown features (e.g. blockquotes, inline HTML,
  and horizontal rules) generates informative error messages
  ([\#804](https://github.com/r-lib/roxygen2/issues/804)).

#### Default usage

- The default formatting for function usage that spans multiple lines
  has now changed. Previously, the usage was wrapped to produce the
  smallest number of lines, e.g.:

  ``` r

  parse_package(path = ".", env = env_package(path),
    registry = default_tags(), global_options = list())
  ```

  Now it is wrapped so that each argument gets its own line
  ([\#820](https://github.com/r-lib/roxygen2/issues/820)):

  ``` r

  parse_package(
    path = ".",
    env = env_package(path),
    registry = default_tags(),
    global_options = list()
  )
  ```

  If you prefer the old behaviour you can put the following in your
  `DESCRIPTION`:

      Roxygen: list(old_usage = TRUE)

#### Code loading

roxygen2 now provides three strategies for loading your code
([\#822](https://github.com/r-lib/roxygen2/issues/822)):

- [`load_pkgload()`](https://roxygen2.r-lib.org/dev/reference/load.md),
  the default, uses [pkgload](https://github.com/r-lib/pkgload).
  Compared to the previous release, this now automatically recompiles
  your package if needed.

- [`load_source()`](https://roxygen2.r-lib.org/dev/reference/load.md)
  attaches required packages and
  [`source()`](https://rdrr.io/r/base/source.html)s all files in `R/`.
  This is a cruder simulation of package loading than pkgload (and
  e.g. is unreliable if you use S4 extensively), but it does not require
  that the package be compiled. Use if the default strategy (used in
  roxygen2 6.1.0 and above) causes you grief.

- [`load_installed()`](https://roxygen2.r-lib.org/dev/reference/load.md)
  assumes you have installed the package. This is best used as part of a
  bigger automated workflow.

You can override the default either by calling (e.g.)
`roxygenise(load_code = "source"))` or by setting the `load` option in
your DESCRIPTION: `Roxygen: list(load = "source")`.

#### Options

- As well as storing roxygen options in the `Roxygen` field of the
  `DESCRIPTION` you can now also store them in `man/roxygen/meta.R`
  ([\#889](https://github.com/r-lib/roxygen2/issues/889)). The
  evaluation of this file should produce a named list that maps option
  names to values.

- roxygen now also looks for templates in `man/roxygen/templates`
  ([\#888](https://github.com/r-lib/roxygen2/issues/888)).

- New `rd_family_title` option: this should be a named list, and is used
  to overrides the default “Other family:” prefix that `@family`
  generates. For example, to override the prefix generated by
  `@family foo` place `rd_family_title <- list(foo = "Custom prefix: ")`
  in `man/roxygen/meta.R`
  ([\#830](https://github.com/r-lib/roxygen2/issues/830),
  [@kevinushey](https://github.com/kevinushey)).

### Breaking changes

- Rd comments (`%`) are automatically escaped in markdown formatted
  text. This is a backward incompatible change because you will need to
  replace existing uses of `\%` with `%`
  ([\#879](https://github.com/r-lib/roxygen2/issues/879)).

- Using `@docType package` no longer automatically adds `-name`. Instead
  document `_PACKAGE` to get all the defaults for package documentation,
  or use `@name` to override the default file name.

- `@S3method` has been removed. It was deprecated in roxygen2 4.0.0
  released 2014-05-02, over 5 years ago.

- Using the old `wrap` option will now trigger a warning, as hasn’t
  worked for quite some time. Suppress the error by deleting the option
  from your `DESCRIPTION`.

#### Extending roxygen2

The process for extending roxygen2 with new tags and new roclets has
been completely overhauled, and is now documented in
[`vignette("extending")`](https://roxygen2.r-lib.org/dev/articles/extending.md).
If you’re one of the few people who have written a roxygen2 extension,
this will break your code - but the documentation, object structure, and
print methods are now so much better that I hope it’s not too annoying!
Because this interface is now documented, it will not change in the
future without warning and a deprecation cycle.

If you have previously made a new roclet, the major changes are:

- The previously internal data structures used to represent blocks and
  tags have been overhauled. They are now documented and stable. See
  [`roxy_block()`](https://roxygen2.r-lib.org/dev/reference/roxy_block.md)
  and
  [`roxy_tag()`](https://roxygen2.r-lib.org/dev/reference/roxy_tag.md)
  for details.

- [`roclet_tags()`](https://roxygen2.r-lib.org/dev/reference/roclet.md)
  is no longer used; instead define a
  [`roxy_tag_parse()`](https://roxygen2.r-lib.org/dev/reference/roxy_tag.md)
  method. For example, if you create a new `@mytag` tag, it will
  generate a class of `roxy_tag_mytag`, and will be parsed by
  `roxy_tag_parse.roxy_tag_mytag()` method. The method should return a
  new
  [`roxy_tag()`](https://roxygen2.r-lib.org/dev/reference/roxy_tag.md)
  object with the `val` field set.

  This means that the `registry` argument is no longer needed and has
  been removed.

- [`rd_section()`](https://roxygen2.r-lib.org/dev/reference/rd_section.md)
  and
  [`roxy_tag_rd()`](https://roxygen2.r-lib.org/dev/reference/roxy_tag_rd.md)
  are now exported so that you can more easily extend
  [`rd_roclet()`](https://roxygen2.r-lib.org/dev/reference/rd_roclet.md)
  with your own tags that generate output in `.Rd` files.

- `global_options` is no longer passed to all roclet methods. Instead,
  use
  [`roxy_meta_get()`](https://roxygen2.r-lib.org/dev/reference/load_options.md)
  to retrieve values stored in the options
  ([\#918](https://github.com/r-lib/roxygen2/issues/918)).

- [`tag_two_part()`](https://roxygen2.r-lib.org/dev/reference/tag_parsers.md)
  and
  [`tag_words()`](https://roxygen2.r-lib.org/dev/reference/tag_parsers.md)
  are now simple functions, not function factories.

- `tag_markdown_restricted()` has been removed because it did exactly
  the same thing as
  [`tag_markdown()`](https://roxygen2.r-lib.org/dev/reference/tag_parsers.md).

A big thanks goes to [@mikldk](https://github.com/mikldk) for starting
on the vignette and motivating me to make the extension process much
more pleasant ([\#882](https://github.com/r-lib/roxygen2/issues/882)).

### Bug fixes and minor improvements

- Empty roxygen2 lines at the start of a block are now silently removed
  ([\#710](https://github.com/r-lib/roxygen2/issues/710)).

- Whitespace is automatically trimmed off the `RoxygenNote` field when
  comparing the installed version of roxygen2 to the version used to
  generate the documentation
  ([\#802](https://github.com/r-lib/roxygen2/issues/802)).

- Files generated on Windows systems now retain their existing line
  endings, or use unix-style line endings for new files
  ([@jonthegeek](https://github.com/jonthegeek),
  [@jimhester](https://github.com/jimhester),
  [\#840](https://github.com/r-lib/roxygen2/issues/840)).

- roxygen2 now recognises fully qualified S4 functions like
  [`methods::setGeneric()`](https://rdrr.io/r/methods/setGeneric.html),
  [`methods::setClass()`](https://rdrr.io/r/methods/setClass.html) and
  [`methods::setMethod()`](https://rdrr.io/r/methods/setMethod.html)
  ([\#880](https://github.com/r-lib/roxygen2/issues/880)).

- Package documentation now converts ORCIDs into a useful link
  ([\#721](https://github.com/r-lib/roxygen2/issues/721)). The package
  logo (if found at `man/images/logo.png`) is now scaled to 120px wide
  ([@peterdesmet](https://github.com/peterdesmet),
  [\#834](https://github.com/r-lib/roxygen2/issues/834)).

- Documenting an S4 method that has a `.local()` wrapper no longer fails
  with an obscure error message
  ([\#847](https://github.com/r-lib/roxygen2/issues/847)).

- Functions documented in `reexports` are now sorted alphabetically by
  package ([\#765](https://github.com/r-lib/roxygen2/issues/765)).

- `@describeIn` can now be used with any combination of function types
  ([\#666](https://github.com/r-lib/roxygen2/issues/666),
  [\#848](https://github.com/r-lib/roxygen2/issues/848)).

- `@description` and `@detail` tags are automatically generated from the
  leading description block, and now have correct line numbers
  ([\#917](https://github.com/r-lib/roxygen2/issues/917)).

- `@example` and `@examples` are interwoven in the order in which they
  appear ([\#868](https://github.com/r-lib/roxygen2/issues/868)).

- In `@examples`, escaped `'` and `"` in strings are no longer doubly
  escaped ([\#873](https://github.com/r-lib/roxygen2/issues/873)).

- `@family` automatically adds `()` when linking to functions
  ([\#815](https://github.com/r-lib/roxygen2/issues/815)), and print
  each link on its own line (to improve diffs).

- When `@inherit`ing from external documentation, `\link{foo}` links are
  automatically transformed to `\link{package}{foo}` so that they work
  in the generated documentation
  ([\#635](https://github.com/r-lib/roxygen2/issues/635)). `\href{}`
  links in external inherited are now inserted correctly (without
  additional [`{}`](https://rdrr.io/r/base/Paren.html))
  ([\#778](https://github.com/r-lib/roxygen2/issues/778)).

- `@inherit`ing a a function with no arguments no longer throws a
  confusing error message
  ([\#898](https://github.com/r-lib/roxygen2/issues/898)).

- `@inheritDotParams` automatically ignores arguments that can’t be
  inherited through `...` because they are used by the current function
  ([@mjskay](https://github.com/mjskay),
  [\#885](https://github.com/r-lib/roxygen2/issues/885)).

- `@inheritDotParams` includes link to function and wraps parameters in
  `\code{}` ([@halldc](https://github.com/halldc),
  [\#842](https://github.com/r-lib/roxygen2/issues/842)).

- `@inheritDotParams` can be repeated to inherit dot docs from multiple
  functions ([@gustavdelius](https://github.com/gustavdelius),
  [\#767](https://github.com/r-lib/roxygen2/issues/767)).

- `@inheritDotParams` avoids multiple `...` arguments
  ([@gustavdelius](https://github.com/gustavdelius),
  [\#857](https://github.com/r-lib/roxygen2/issues/857)).

- `@inheritParams` ignores leading dots when comparing argument names
  ([\#862](https://github.com/r-lib/roxygen2/issues/862)).

- `@inheritParams` warns if there are no parameters that require
  documentation ([\#836](https://github.com/r-lib/roxygen2/issues/836)).

- `@param` containing only whitespace gives a clear warning message
  ([\#869](https://github.com/r-lib/roxygen2/issues/869)).

- Multiple `@usage` statements in a single block now generate a warning.
  Previously, the first was used without a warning.

## roxygen2 6.1.1

CRAN release: 2018-11-07

- Now specifically imports recent version of desc package (\>= 1.2.0) to
  fix various parsing issues ([@crsh](https://github.com/crsh),
  [\#773](https://github.com/r-lib/roxygen2/issues/773),
  [\#777](https://github.com/r-lib/roxygen2/issues/777),
  [\#779](https://github.com/r-lib/roxygen2/issues/779)). Multi-line
  DESCRIPTION collate directives now correctly parsed on windows
  ([@brodieG](https://github.com/brodieG),
  [\#790](https://github.com/r-lib/roxygen2/issues/790)).

- [`roxygenise()`](https://roxygen2.r-lib.org/dev/reference/roxygenize.md)
  no longer recompiles packages containing src code
  ([\#784](https://github.com/r-lib/roxygen2/issues/784)).

- [`roxygenise()`](https://roxygen2.r-lib.org/dev/reference/roxygenize.md)
  now stops with an informative error message when run in a directory
  that’s not the package root ([@mikmart](https://github.com/mikmart),
  [\#704](https://github.com/r-lib/roxygen2/issues/704)).

## roxygen2 6.1.0

CRAN release: 2018-07-27

### New features

- The `NAMESPACE` roclet now works in two passes - it first generates
  the `NAMESPACE` containing only import directives because this can be
  generated without evaluating the code in the package. This alleviates
  a problem where it was previously possible to get into a state that
  you could only get out of by carefully editing the `NAMESPACE` by hand
  ([\#372](https://github.com/r-lib/roxygen2/issues/372)).

- `@evalRd foo()` evaluates `foo()` defined in the package namespace and
  inserts the results into the current block
  ([\#645](https://github.com/r-lib/roxygen2/issues/645)). The code
  should return a character vector with one entry for each line (and
  they should not start with `#'`).

  There are two small limitations to the current implementation:

  1.  The generated roxygen will not affect the `@md`/`@noMd` status
  2.  `@evalRd` does not work inside templates.

- `@evalNamespace` does for `NAMESPACE` what `@evalRd` does for Rd
  files: you give it R code that produces a literal entry in `NAMESPACE`
  when run. This should make it easier to export functions that are
  generated by other functions in your package
  ([\#531](https://github.com/r-lib/roxygen2/issues/531),
  [@egnha](https://github.com/egnha)).

- `@inherits` can now inherit examples
  ([\#588](https://github.com/r-lib/roxygen2/issues/588)).

- [`vignette("rd-functions")`](https://roxygen2.r-lib.org/dev/articles/rd-functions.md)
  received a thorough updating for current best-practices. The vignette
  still needs more work so pull requests are greatly appreciated
  ([\#650](https://github.com/r-lib/roxygen2/issues/650)).

- [`roxygenise()`](https://roxygen2.r-lib.org/dev/reference/roxygenize.md)
  uses
  [`pkgload::load_all()`](https://pkgload.r-lib.org/reference/load_all.html)
  instead of a home grown solution to simulate package loading (this is
  needed because roxygen2 uses run-time information to generate the
  documentation). This should reduce S4 related problems and ensures
  that `devtools::document()` and
  [`roxygenise()`](https://roxygen2.r-lib.org/dev/reference/roxygenize.md)
  always have exactly the same behaviour
  ([\#568](https://github.com/r-lib/roxygen2/issues/568),
  [\#595](https://github.com/r-lib/roxygen2/issues/595)).

- If an inherited section cannot be found, the warning contains the help
  page from which that section was requested
  ([\#732](https://github.com/r-lib/roxygen2/issues/732),
  [@krlmlr](https://github.com/krlmlr)).

- roxygen2 now always reads and writes using UTF-8 encoding. If used
  with a package that does not have `Encoding: UTF-8` in the
  DESCRIPTION, you’ll now get a warning
  ([\#564](https://github.com/r-lib/roxygen2/issues/564),
  [\#592](https://github.com/r-lib/roxygen2/issues/592)).

### Extension API

- Roxygen blocks now have an official structure as encoded in
  [`roxy_block()`](https://roxygen2.r-lib.org/dev/reference/roxy_block.md).
  It is a named list containing the tags with attributes providing other
  metadata.

- The `parsed` argument to
  [`roclet_process()`](https://roxygen2.r-lib.org/dev/reference/roclet.md)
  have been replaced with separate `blocks` and `env` arguments.

- New
  [`roclet_preprocess()`](https://roxygen2.r-lib.org/dev/reference/roclet.md)
  generic makes it possible for roclets to perform actions before code
  is evaluated.

- [`parse_package()`](https://roxygen2.r-lib.org/dev/reference/parse_package.md),
  [`parse_file()`](https://roxygen2.r-lib.org/dev/reference/parse_package.md)
  and `parse_code()` provide an exported API that allows you to use
  roxygen’s parsing code independently of creating roclets.

### Minor improvements and bug fixes

- All tags (including `@alias`) are now de-duplicated and consistently
  sorted. This reduces spurious diffs
  ([\#586](https://github.com/r-lib/roxygen2/issues/586),
  [@flying-sheep](https://github.com/flying-sheep)).

- `@concept` now generates one `\concept` per tag
  ([\#611](https://github.com/r-lib/roxygen2/issues/611)).

- The default `@description` (i.e. the title) is now added much later in
  the process. That means that `@inherit description` now works when you
  have specified a title for the inheritor
  ([\#629](https://github.com/r-lib/roxygen2/issues/629)) and the
  default description is slightly nicer when merging multiple blocks.

- `@family` automatically adds its value to concepts
  ([\#611](https://github.com/r-lib/roxygen2/issues/611)).

- `@inherits`: The mechanism for extracting inherited Rd does a better
  job of preserving escapes
  ([\#624](https://github.com/r-lib/roxygen2/issues/624))

- Empty `.Rbuildignore` now handled correctly
  ([\#576](https://github.com/r-lib/roxygen2/issues/576)).

- Stricter regular expression ensures only files ending with `.R` or
  `.r` are parsed for roxygen comments
  ([\#625](https://github.com/r-lib/roxygen2/issues/625)).

- Objects with names starting with a dot are now by default documented
  in files with prefix ‘dot-’.

- Roclets can now access global options as designed. This allows
  templates to use markdown formatting if set globally
  ([\#594](https://github.com/r-lib/roxygen2/issues/594)).

- You can now autogenerate package documentation even if you don’t have
  `Authors@R` ([\#606](https://github.com/r-lib/roxygen2/issues/606)).

- Multiple given and/or family names are now supported in the
  `Authors@R` field of the DESCRIPTION file
  ([\#672](https://github.com/r-lib/roxygen2/issues/672),
  [@sgibb](https://github.com/sgibb)).

- If a package logo exists (`man/figures/logo.png`) it will be
  automatically included in generated package docs
  ([\#609](https://github.com/r-lib/roxygen2/issues/609)).

- Usage for data objects now correctly generated, avoiding double
  escaping other components of usage
  ([\#562](https://github.com/r-lib/roxygen2/issues/562)).

- Improvements to markdown translation:

  - Code in link text is now properly rendered as code
    ([\#620](https://github.com/r-lib/roxygen2/issues/620),
    [@egnha](https://github.com/egnha)).

  - Whitespace between words in link text is now preserved as single
    space for links of the form `[text][fcn]` and `[text](URL)`
    ([\#628](https://github.com/r-lib/roxygen2/issues/628),
    [\#754](https://github.com/r-lib/roxygen2/issues/754),
    [\#760](https://github.com/r-lib/roxygen2/issues/760),
    [@egnha](https://github.com/egnha) and
    [@jennybc](https://github.com/jennybc)).

  - `%` in inline code
    ([\#640](https://github.com/r-lib/roxygen2/issues/640)), code blocks
    ([@nteetor](https://github.com/nteetor),
    [\#699](https://github.com/r-lib/roxygen2/issues/699)) and links
    ([\#724](https://github.com/r-lib/roxygen2/issues/724)) is now
    automatically escaped.

  - Parsing of markdown links has been tweaked to reduce false positives
    ([\#555](https://github.com/r-lib/roxygen2/issues/555)). If you
    still get a false positive, you can now put `\\` in front of the `[`
    to avoid it being converted to a link
    ([\#720](https://github.com/r-lib/roxygen2/issues/720)). Links can
    no longer be followed by `{` to avoid spurious matches to Rd
    commands like `\Sexpr{}`.

  - Unsupported markdown features now generate a mildly helpful warning
    instead of throwing an utterly useless error
    ([\#560](https://github.com/r-lib/roxygen2/issues/560)).

- [`person()`](https://rdrr.io/r/utils/person.html) now supports all
  [MARC Relator](https://www.loc.gov/marc/relators/relaterm.html) role
  codes ([\#662](https://github.com/r-lib/roxygen2/issues/662),
  [@publicus](https://github.com/publicus)).

- `topic_add_usage()` now outputs formatted “Usage” section with max
  width of 80 characters thanks to a now more flexible `wrap_string()`
  ([@JoshOBrien](https://github.com/JoshOBrien),
  [\#719](https://github.com/r-lib/roxygen2/issues/719)).

## roxygen2 6.0.1

CRAN release: 2017-02-06

- Allowing empty lines in .Rbuildignore. Previously, empty lines caused
  all files to be ignored.
  ([\#572](https://github.com/r-lib/roxygen2/issues/572),
  [@jakob-r](https://github.com/jakob-r))

- Automatically generating a usage section for an infix function
  containing “\<-” no longer removes “\<-” from the function name
  ([\#554](https://github.com/r-lib/roxygen2/issues/554)).

## roxygen2 6.0.0

CRAN release: 2017-01-31

### Markdown

- Most fields can now be written using Markdown markup instead of the
  traditional Rd language. You can turn on Markdown globally by adding
  `Roxygen: list(markdown = TRUE)` to `DESCRIPTION`. The `@md` / `@noMd`
  tags turn Markdown parsing on / off for the given block. See
  `vignette("markdown")` for more details
  ([\#364](https://github.com/r-lib/roxygen2/issues/364),
  [\#431](https://github.com/r-lib/roxygen2/issues/431),
  [\#499](https://github.com/r-lib/roxygen2/issues/499),
  [\#506](https://github.com/r-lib/roxygen2/issues/506),
  [\#507](https://github.com/r-lib/roxygen2/issues/507)), by
  [@gaborcsardi](https://github.com/gaborcsardi)

### Improved inheritance

- New `@inheritDotParams` allows you to automatically generate parameter
  documentation for `...` for the common case where you pass `...` on to
  another function
  ([\#512](https://github.com/r-lib/roxygen2/issues/512)). Because you
  often override some arguments, it comes with a flexible specification
  for argument selection:

  - `@inheritDotParams foo` takes all parameters from `foo()`
  - `@inheritDotParams foo a b e:h` takes parameters `a`, `b`, and all
    parameters between `e` and `h`
  - `@inheritDotParams foo -x -y` takes all parameters except for `x`
    and `y`.

  The documentation generated is similar to the style used in
  [`?plot`](https://rdrr.io/r/graphics/plot.default.html) and will
  eventually be incorporated in to RStudio’s autocomplete.

- New `@inherit` generalises `@inheritParams`, and allows to you inherit
  parameters, return, references, title, description, details, sections,
  and seealso. The default `@inherit my_fun` will inherit all, you can
  document an object entirely by specifying only the `@inherit` tag.
  Alternatively, you can select specific tags to inherit with
  `@inherit my_fun return params`
  ([\#384](https://github.com/r-lib/roxygen2/issues/384)).

- New `@inheritSection fun title` allows you to inherit the contents of
  a single section from another topic
  ([\#513](https://github.com/r-lib/roxygen2/issues/513)).

- `@inheritParams` now works recursively, so that you can inherit
  parameters from a function that inherited its parameters from
  somewhere else. It also better handles `\dots` as an alias for `...`
  ([\#504](https://github.com/r-lib/roxygen2/issues/504)).

### Minor improvements and bug fixes

#### Tags

- `@aliases` are no longer sorted alphabetically, but instead match the
  order of their usage. This gives you more control in pkgdown.

- `@describeIn` now escapes special characters in function names
  ([\#450](https://github.com/r-lib/roxygen2/issues/450)).

- `@family` see alsos are added in the same order they appear, not
  alphabetically
  ([\#315](https://github.com/r-lib/roxygen2/issues/315)). Fixed an
  issue where `.`s were sometimes added between words within a `@family`
  tag ([\#477](https://github.com/r-lib/roxygen2/issues/477),
  [@kevinushey](https://github.com/kevinushey)).

- `@author` is rendered after `@seealso`.

- `@example` gives a nice warning message if you accidentally use it
  instead of `@examples`
  ([\#494](https://github.com/r-lib/roxygen2/issues/494)). Multiple
  `@examples` sections are merged
  ([\#472](https://github.com/r-lib/roxygen2/issues/472),
  [@krlmlr](https://github.com/krlmlr)).

- Roxygen will no longer write out topics that don’t have a name or
  title, and will instead generate a warning. This makes it easier to
  detect if you’ve accidentally used `@rdname` with an incorrect value
  ([\#474](https://github.com/r-lib/roxygen2/issues/474)).

#### S3

- Non-primitive, internal S3 generics (e.g. ‘rbind’, ‘cbind’) are now
  properly detected as S3 generics.
  ([\#488](https://github.com/r-lib/roxygen2/issues/488),
  [@kevinushey](https://github.com/kevinushey))

- Ensure that `functions` with S3 class are still treated as functions
  ([\#455](https://github.com/r-lib/roxygen2/issues/455)).

- S3 method declarations via `R.methodS3::setMethodS3()` and function
  declarations via
  [`R.oo::setConstructorS3()`](https://henrikbengtsson.github.io/R.oo/reference/setConstructorS3.html)
  are now supported
  ([@HenrikBengtsson](https://github.com/HenrikBengtsson),
  [\#525](https://github.com/r-lib/roxygen2/issues/525)).

#### S4

- You can now document `setClassUnion()`s
  ([\#514](https://github.com/r-lib/roxygen2/issues/514)).

- The default alias for S4 method now re-adds trailing ANY signatures
  that are sometimes dropped
  ([\#460](https://github.com/r-lib/roxygen2/issues/460)).

- Back references are now wrapped over multiple lines, if long
  ([\#493](https://github.com/r-lib/roxygen2/issues/493),
  [@LiNk-NY](https://github.com/LiNk-NY)).

#### Other

- `"_PACKAGE"` documentation now generates a default `@seealso`
  combining the `URL` and `BugReport` fields, and a default `@author`
  field generated from the `Authors@R` field
  ([\#527](https://github.com/r-lib/roxygen2/issues/527)). It now works
  from
  [`roxygenise()`](https://roxygen2.r-lib.org/dev/reference/roxygenize.md);
  before it only worked from `devtools::document()`
  ([\#439](https://github.com/r-lib/roxygen2/issues/439),
  [@krlmlr](https://github.com/krlmlr)).

- Manually created `NAMESPACE` or documentation files are never
  overwritten, even if using `roxygen2` for the first time
  ([@krlmlr](https://github.com/krlmlr),
  [\#436](https://github.com/r-lib/roxygen2/issues/436)).

- Changes to DESCRIPTION (i.e. `Collate:` and `RoxygenNote`) now use the
  desc package. This will minimise spurious changes
  ([\#430](https://github.com/r-lib/roxygen2/issues/430)).

- `default_data_format()` has been renamed to
  [`object_format()`](https://roxygen2.r-lib.org/dev/reference/object_format.md).

- New
  [`roclet_find()`](https://roxygen2.r-lib.org/dev/reference/roclet_find.md)
  provides a more flexible way to specify roclets: as roclet name
  (e.g. “rd_roclet”), in an package (“foo::roclet_bar”), or with options
  (“foo::roclet_bar(baz = TRUE)”).

- The usage of replacement functions uses non-breaking spaces so that
  `<-` will never get put on its own line
  ([\#484](https://github.com/r-lib/roxygen2/issues/484)).

- Roxygen now parses nonASCII documentation correctly (as long as UTF-8
  encoded or specified Encoding in DESCRIPTION)
  ([\#532](https://github.com/r-lib/roxygen2/issues/532),
  [@shrektan](https://github.com/shrektan)), and ignores files listed in
  `.Rbuildignore`
  ([\#446](https://github.com/r-lib/roxygen2/issues/446),
  [@fmichonneau](https://github.com/fmichonneau)).

### Extending roxygen2

- Deprecated `register.preref.parser()` and `register.preref.parsers()`
  have been removed. `register_tags()` has also been removed in favour
  of a new
  [`roclet_tags()`](https://roxygen2.r-lib.org/dev/reference/roclet.md)
  generic.

- [`roclet()`](https://roxygen2.r-lib.org/dev/reference/roclet.md) (the
  constructor),
  [`roclet_tags()`](https://roxygen2.r-lib.org/dev/reference/roclet.md),
  [`roclet_process()`](https://roxygen2.r-lib.org/dev/reference/roclet.md)
  [`roclet_output()`](https://roxygen2.r-lib.org/dev/reference/roclet.md),
  `roc_clean()` and now exported making it possible to create roclets in
  other packages. Helper functions
  [`roxy_tag()`](https://roxygen2.r-lib.org/dev/reference/roxy_tag.md)
  and
  [`roxy_tag_warning()`](https://roxygen2.r-lib.org/dev/reference/roxy_tag.md)
  are also exported.

- `new_roclet()` is no longer exported - use
  [`roclet()`](https://roxygen2.r-lib.org/dev/reference/roclet.md)
  instead.

## roxygen2 5.0.1

CRAN release: 2015-11-11

- Use [`ls()`](https://rdrr.io/r/base/ls.html), not
  [`names()`](https://rdrr.io/r/base/names.html) to list elements of
  environment: fixes R 3.1.0 incompatibility
  ([\#422](https://github.com/r-lib/roxygen2/issues/422),
  [@kevinushey](https://github.com/kevinushey)).

- `@export` again allows trailing new line
  ([\#415](https://github.com/r-lib/roxygen2/issues/415)).

- Fixed bug in `@noRd`, where usage would cause error
  ([\#418](https://github.com/r-lib/roxygen2/issues/418)).

## roxygen2 5.0.0

CRAN release: 2015-10-28

### New features

- Roxygen now records its version in a single place: the `RoxygenNote`
  field in the `DESCRIPTION`
  ([\#338](https://github.com/r-lib/roxygen2/issues/338)). This will be
  the last time an roxygen2 upgrade changes every file in `man/`.

- You can now easily re-export functions that you’ve imported from
  another package:

  ``` r

  #' @export
  magrittr::`%>%`
  ```

  All imported-and-re-exported functions will be documented in the same
  file (`rexports.Rd`), containing a brief description and links to the
  original documentation
  ([\#376](https://github.com/r-lib/roxygen2/issues/376)).

- You can more easily generate package documentation by documenting the
  special string “\_PACKAGE” ([@krlmlr](https://github.com/krlmlr),
  [\#349](https://github.com/r-lib/roxygen2/issues/349)):

  ``` r

  #' @details Details
  "_PACKAGE"
  ```

  The title and description will be automatically filled in from the
  `DESCRIPTION`.

- New tags `@rawRd` and `@rawNamespace` allow you to insert raw
  (unescaped) in Rd and the `NAMESPACE` (this is useful for conditional
  imports). `@evalRd()` is similar, but instead of literal Rd, you give
  it R code that produces literal Rd code when run. This should make it
  easier to experiment with new types of output
  ([\#385](https://github.com/r-lib/roxygen2/issues/385)).

- roxygen2 now parses the source code files in the order specified in
  the `Collate` field in `DESCRIPTION`. This improves the ordering of
  the generated documentation when using `@describeIn` and/or `@rdname`
  split across several `.R` files, as often happens when working with S4
  ([\#323](https://github.com/r-lib/roxygen2/issues/323),
  [\#324](https://github.com/r-lib/roxygen2/issues/324)).

### Minor features and bug fixes

- The contents of documented functions are now also parsed for roxygen
  comments. This allows, e.g., documenting a parameter’s type close to
  where this type is checked, or documenting implementation details
  close to the source, and simplifies future extensions such as the
  documentation of R6 classes
  ([\#397](https://github.com/r-lib/roxygen2/issues/397),
  [@krlmlr](https://github.com/krlmlr)).

- Data objects get a simpler default `@format` that describes only the
  object’s class and dimensions. The former default, generated by
  generated by [`str()`](https://rdrr.io/r/utils/str.html), didn’t
  usually produce useful output and was quite slow. The new S3 generic
  `default_data_format()` generates the format and can be overridden to
  generate a custom format
  ([\#410](https://github.com/r-lib/roxygen2/issues/410),
  [@krlmlr](https://github.com/krlmlr)).

- The roxygen parsers has been completely rewritten in C++
  ([\#295](https://github.com/r-lib/roxygen2/issues/295)). This gives a
  nice performance boost and gives:

  - Better error messages: you now get the exact the line number of the
    tag, not just the start of the block.

  - The parser has been simplified a little: tags now must always start
    on a new line. This is recommended practice anyway, and it means
    that escaping inline `@` (with `@@`) is now optional.
    ([\#235](https://github.com/r-lib/roxygen2/issues/235))

  - Unknown tags now emit a warning, rather than an error.

- `@examples` no longer complains about non-matching braces inside
  strings ([\#329](https://github.com/r-lib/roxygen2/issues/329)).

- `@family` now cross-links each manual page only once, instead of
  linking to all aliases
  ([@gaborcsardi](https://github.com/gaborcsardi),
  [\#283](https://github.com/r-lib/roxygen2/issues/283),
  [\#367](https://github.com/r-lib/roxygen2/issues/367)).

- The special `@include` parser has also been rewritten in C++, giving a
  performance boost for larger packages
  ([\#401](https://github.com/r-lib/roxygen2/issues/401)). This is
  particularly important because it’s also called from
  `devtools::load_all()`. Additionally, a space before `@include` is no
  longer necessary ([@krlmlr](https://github.com/krlmlr),
  [\#342](https://github.com/r-lib/roxygen2/issues/342)).

- `@inheritParams foo::bar` ensures that `%` remains escaped
  ([\#313](https://github.com/r-lib/roxygen2/issues/313)).

- If you document multiple arguments with one `@param`,
  (e.g. `@param a,b,c`) each parameter will get a space after it so it
  can be wrapped in the generated Rd file
  ([\#373](https://github.com/r-lib/roxygen2/issues/373)).

- `@section`s with identical titles are now merged together, just like
  `@description` and `@details`. This is useful in conjunction with the
  `@rdname` tag. ([@krlmlr](https://github.com/krlmlr),
  [\#300](https://github.com/r-lib/roxygen2/issues/300)).

- Automatic `@usage` is now correctly generated for functions with
  string arguments containing `"\""`
  ([\#265](https://github.com/r-lib/roxygen2/issues/265)).

- [`load_options()`](https://roxygen2.r-lib.org/dev/reference/load_options.md)
  is now exported so `devtools::document()` doesn’t have to run
  [`update_collate()`](https://roxygen2.r-lib.org/dev/reference/update_collate.md)
  twice ([\#395](https://github.com/r-lib/roxygen2/issues/395)).

- [`update_collate()`](https://roxygen2.r-lib.org/dev/reference/update_collate.md)
  only rewrites the `Collate` entry in the DESCRIPTION file when it
  changes ([\#325](https://github.com/r-lib/roxygen2/issues/325),
  [\#723](https://github.com/r-lib/roxygen2/issues/723)).

- An empty `NAMESPACE` file is written if it is maintained by `roxygen2`
  ([@krlmlr](https://github.com/krlmlr),
  [\#348](https://github.com/r-lib/roxygen2/issues/348)).

- Data that is not lazy-loaded can be documented
  ([@krlmlr](https://github.com/krlmlr),
  [\#390](https://github.com/r-lib/roxygen2/issues/390)).

### Internal changes

- `register.preref.parser()` and `register.preref.parsers()` have been
  deprecated - please use `register_tags()` instead.

- Parser callbacks registered with `register_tags()` are now called for
  fields parsed from the “introduction” (the text before the first tag)
  ([@gaborcsardi](https://github.com/gaborcsardi),
  [\#370](https://github.com/r-lib/roxygen2/issues/370)).

## roxygen2 4.1.1

CRAN release: 2015-04-15

- Formatting of the `Authors@R` field in the DESCRIPTION file is now
  retained ([@jranke](https://github.com/jranke),
  [\#330](https://github.com/r-lib/roxygen2/issues/330)).

- The collate roclet falls back to
  [`base::strwrap()`](https://rdrr.io/r/base/strwrap.html) when
  generating the collate field. This makes roxygen2 compatible with the
  next version of stringr.

- New “vignette” roclet. This vignette automatically rebuilds all out of
  date vignettes
  ([\#314](https://github.com/r-lib/roxygen2/issues/314)).

- An off-by-one error in the C++ Roxygen preparser was fixed.

- The new `@backref` tag makes it possible to override the sourceref for
  R code generators like `Rcpp` ([@krlmlr](https://github.com/krlmlr),
  [\#291](https://github.com/r-lib/roxygen2/issues/291),
  [\#294](https://github.com/r-lib/roxygen2/issues/294)).

## roxygen2 4.1.0

CRAN release: 2014-12-13

- The source of the documentation is added to autogenerated `.Rd` files.

- If there are no `@include` tags, roxygen2 leaves the collate field
  alone. This makes it easier to convert an existing project that uses a
  predefined collate, but if you start with `@include` and later remove
  them, you’ll need to also remove the collate field
  ([\#302](https://github.com/r-lib/roxygen2/issues/302),
  [\#303](https://github.com/r-lib/roxygen2/issues/303)).

- Protected a [`dir()`](https://rdrr.io/r/base/list.files.html) with
  `sort_c()` - If you’d noticed an inconsistency in ordering between
  `devtools::document()` and `devtools::check()` this was the cause of
  that.

- Fixed broken regular expression that caused problems with stringr
  1.0.0.

- The `Authors@R` field in `DESCRIPTION` is now longer
  wrapped([@krlmlr](https://github.com/krlmlr),
  [\#284](https://github.com/r-lib/roxygen2/issues/284)).

- `@describeIn` with plain functions now correctly includes the function
  name and can be applied to data documentation.
  ([@jimhester](https://github.com/jimhester),
  [\#285](https://github.com/r-lib/roxygen2/issues/285),
  [\#288](https://github.com/r-lib/roxygen2/issues/288)).

- Works again when called from `Rscript` and `methods` is not loaded
  ([@krlmlr](https://github.com/krlmlr),
  [\#305](https://github.com/r-lib/roxygen2/issues/305)).

## roxygen2 4.0.2

CRAN release: 2014-09-02

- If you don’t use `@exports` or other namespace directives, your
  namespace file will not be touched
  ([\#276](https://github.com/r-lib/roxygen2/issues/276)).

- Methods no longer automatically attempt to inherit parameters from
  their generic. It’s too fraught with difficulty
  ([\#261](https://github.com/r-lib/roxygen2/issues/261)).

- Roxygen now understands what to do with `setReplaceMethod()`
  ([\#266](https://github.com/r-lib/roxygen2/issues/266)).

- Parameter documentation is ordered according to the order of the
  formals, if possible ([@krlmlr](https://github.com/krlmlr),
  [\#63](https://github.com/r-lib/roxygen2/issues/63)).

- Export
  [`is_s3_method()`](https://roxygen2.r-lib.org/dev/reference/is_s3_generic.md).

- Roxygen no longer fails when run in non-UTF-8 locales on windows.

## roxygen2 4.0.1

CRAN release: 2014-05-17

- Explicit `updateRoxygen()` is no longer needed -
  [`roxygenize()`](https://roxygen2.r-lib.org/dev/reference/roxygenize.md)
  does the right thing the first time it is run.

- Exporting a S4 generic works
  ([\#246](https://github.com/r-lib/roxygen2/issues/246)).

- [`roxygenise()`](https://roxygen2.r-lib.org/dev/reference/roxygenize.md)
  no longer complains about absence of `wrap` field because it’s so
  unlikely that anyone wants the old behaviour
  ([\#245](https://github.com/r-lib/roxygen2/issues/245)).

## roxygen2 4.0.0

CRAN release: 2014-05-02

roxygen2 4.0.0 is a major update to roxygen2 that makes provides
enhanced error handling and considerably safer default behaviour. Now,
roxygen2 will never overwrite a file that it did not create. This means
that before you run it for the first time, you’ll need to run
`roxygen2::upgradeRoxygen()`. That will flag all existing files as being
created by roxygen2.

### New features

- Six vignettes provide a comprehensive overview of using roxygen2 in
  practice. Run `browseVignettes("roxygen2")` to access.

- `@describeIn` makes it easier to describe multiple functions in one
  file. This is especially useful if you want to document methods with
  their generic, or with a common class, but it’s also useful if you
  want to document multiple related functions in one file
  ([\#185](https://github.com/r-lib/roxygen2/issues/185)).

- `@field` documents the fields on a reference class
  ([\#181](https://github.com/r-lib/roxygen2/issues/181)). It works the
  same way as `@slot` for S4 classes.

- You can now document objects defined elsewhere (like datasets) by
  documenting their name as a string
  ([\#221](https://github.com/r-lib/roxygen2/issues/221)). For example,
  to document an dataset called `mydata`, you can do:

  ``` r

  #' Mydata set
  #'
  #' Some data I collected about myself
  "mydata"
  ```

- roxygen2 now adds a comment to all generated files so that you know
  they’ve been generated, and should not be hand edited.

- roxygen2 no longer wraps the text in Rd files by default, i.e. the
  default option is `wrap = FALSE` now. To override it, you have to
  specify a field `Roxygen: list(wrap = TRUE)` in `DESCRIPTION`
  ([\#178](https://github.com/r-lib/roxygen2/issues/178)).

- Roxygenise automatically deletes out-of-date Rd files in `man/`.

### Improved error handling

- roxygen2 will never overwrite a file that was not generated by
  roxygen2. This means that the first time you use this version of
  roxygen, you’ll need to delete all existing Rd files.
  [`roxygenise()`](https://roxygen2.r-lib.org/dev/reference/roxygenize.md)
  gains a clean argument that will automatically remove any files
  previously created by roxygen2.

- Parsing is stricter: many issues that were previously warnings are now
  errors. All errors should now give you the line number of the roxygen
  block associated with the error.

- Every input is now checked to make sure that you have matching braces
  (e.g. every `{` has a matching `}`). This should prevent frustrating
  errors that require careful reading of `.Rd` files
  ([\#183](https://github.com/r-lib/roxygen2/issues/183)).

- `@section` titles and `@export` tags can now only span a single line
  to prevent common bugs.

- `@S3method` is deprecated - just use `@export`
  ([\#198](https://github.com/r-lib/roxygen2/issues/198)).

- Namespace tags now throw parsing errors if you give them bad inputs
  ([\#220](https://github.com/r-lib/roxygen2/issues/220)).

- Better error message if you try to document something other than NULL,
  an assignment, a class, a generic or a method
  ([\#194](https://github.com/r-lib/roxygen2/issues/194)).

### Bug fixes and minor improvements

- Better parsing of non-syntactic function names in other packages when
  used in `@inheritParams`
  ([\#236](https://github.com/r-lib/roxygen2/issues/236)).

- Deprecated arguments to
  [`roxygenise()`](https://roxygen2.r-lib.org/dev/reference/roxygenize.md)
  (`roxygen.dir`, `copy.package`, `overwrite`, `unlink.target`) removed.

- Remove unneeded codetools and tools dependencies.

- Bump required Rcpp version to 0.11.0, and remove custom makefiles.

- Non-syntactic argument names (like `_x`) are now surrounded by
  back-ticks in the usage
  ([\#191](https://github.com/r-lib/roxygen2/issues/191)).

- The internal parsers are no longer part of the public roxygen2
  interface.

- Usage statements in generated roxygen statements non-longer contain
  non-ASCII characters and will be wrapped if long
  ([\#180](https://github.com/r-lib/roxygen2/issues/180)).

- By default, reference classes now only document their own methods, not
  their methods of parents
  ([\#201](https://github.com/r-lib/roxygen2/issues/201)).

- Default aliases always include the original name of the object, even
  if overridden by `@name`. This also means that `A <- setClass("A")`
  will get two aliases by default: `A` and `A-class`
  ([\#202](https://github.com/r-lib/roxygen2/issues/202)). Use
  `@aliases NULL` to suppress default alias.

- Non-syntactic class names (like `<-`) are now escaped in the usage
  section of S4 methods
  ([\#205](https://github.com/r-lib/roxygen2/issues/205)).

- Eliminated two more cases where wrapping occurred even when
  `wrap = FALSE`.

## roxygen2 3.1.0

CRAN release: 2014-01-29

### Documentation for reference classes

It’s now possible to document reference classes, using the “docstring”
convention described in `?setRefClass`. If you want to provide a short
paragraph description of what a method does, make the first component of
the message a string containing the description, e.g.:

``` r
setRefClass("A", methods = list(
  f = function(a, b) {
    "Take numbers \code{a} and \code{b} and add them together"
    a + b
  }
))
```

Unlike the documentation for R functions, the documentation for methods
can be quite succinct.

Roxygen adopts the convention that documented methods are public, and
will be listed in the man page for the object. Undocumented methods are
private and will not be shown in the documentation. The methods for all
superclasses are also listed, so that you don’t need to flip through
multiple pages of documentation to understand what you can do with an
object. All documented methods will be placed in a bulleted list in a
section titled “Methods”, the method usage will be automatically
prepended to the docstring.

### Minor fixes and improvements

- Fixes for Rcpp 0.11.0 compatibility.

- [`roxygenise()`](https://roxygen2.r-lib.org/dev/reference/roxygenize.md)
  now invisible returns a list of all files generated by individual
  roclets. This is useful for tools that want to figure out if there are
  extra files in the `man/` directory.

- [`is_s3_generic()`](https://roxygen2.r-lib.org/dev/reference/is_s3_generic.md)
  now recognises group generics
  ([\#166](https://github.com/r-lib/roxygen2/issues/166)).

- Don’t try and add parameters for data objects
  ([\#165](https://github.com/r-lib/roxygen2/issues/165)).

- Sort output of families using C locale
  ([\#171](https://github.com/r-lib/roxygen2/issues/171)).

- `@family` now escapes function names in references
  ([\#172](https://github.com/r-lib/roxygen2/issues/172)).

## roxygen2 3.0.0

CRAN release: 2013-12-06

roxygen2 now fully supports S4 and RC (reference classes) - you should
no longer need to manually add `@alias` or `@usage` tags for S4 classes,
methods and generics, or for RC classes.

- The default usage definitions are much better, generating the correct
  usage for data sets
  ([\#122](https://github.com/r-lib/roxygen2/issues/122)), S3 methods
  (without additional `@method` tag), S4 generics, S4 methods, and for
  replacement ([\#119](https://github.com/r-lib/roxygen2/issues/119))
  and infix functions. Backslashes in function arguments in are
  correctly escaped. Usage statements also use a more sophisticated line
  wrapping algorithm so that they should cause fewer problems with the R
  CMD check line limit.
  ([\#89](https://github.com/r-lib/roxygen2/issues/89),
  [\#125](https://github.com/r-lib/roxygen2/issues/125)).

- S4 classes, S4 methods, and RC classes are given better default
  topics, and the file names corresponding to those topics are shorter.

- S4 methods will automatically inherit parameter documentation from
  their generic.

- `@slot name description` allows you to document the slots of a S4
  class.

S3 support has also been improved: roxygen2 now figures out whether a
function is a S3 method or generic. (In the rare cases it does so
incorrectly, use `@method` to manually describe the generic and class
associated with a method). This means you can remove existing uses of
`@method`, and can replace `@S3method` with `@export`.

Roxygen now has support for package specific options through the
`Roxygen` field in the `DESCRIPTION`. The value of the field should be R
code that results in a list. Currently only `wrap` and `roclet` values
are supported:

- Turn off Rd re-wrapping with adding `Roxygen: list(wrap = FALSE)`

- Change the default roclets by specifying
  `Roxygen: list(roclets = c("collate", "rd"))`

Roxygen 3.0 also includes a number of minor fixes and improvements:

- Infix functions are now escaped correctly in the `NAMESPACE`. (Thanks
  to [@crowding](https://github.com/crowding),
  [\#111](https://github.com/r-lib/roxygen2/issues/111))

- [`roxygenise()`](https://roxygen2.r-lib.org/dev/reference/roxygenize.md)
  now works more like `devtools::document()` and only ever works in the
  current directory. The arguments `roxygen.dir`, `overwrite`,
  `copy.package` and `unlink.target` have been deprecated due to
  potential data loss problems.

- The collate roclet is no longer a roclet: it processes R files using
  custom code (only statically, not dynamically) and is designed to be
  executed before the code is sourced. Run
  [`update_collate()`](https://roxygen2.r-lib.org/dev/reference/update_collate.md)
  to update the Collate directive based on `@include` tags - if there
  are none present, a collate directive will not be generated.

- `@useDynLib` now works with more possible specifications - if you
  include a comma in the tag value, the output will be passed as is.
  This means that `@useDynLib mypackage, .registration = TRUE` will now
  generate `useDynLib(mypackage, .registration = TRUE)` in the
  `NAMESPACE`. ([\#124](https://github.com/r-lib/roxygen2/issues/124))

- `inst` directory not created by default
  ([\#56](https://github.com/r-lib/roxygen2/issues/56)).

- Explicitly depend on `utils` and `methods` packages to make roxygen
  compatible with `Rscript`
  ([\#72](https://github.com/r-lib/roxygen2/issues/72)). Import `digest`
  package instead of depending on it.

- Always use C locale when sorting `NAMESPACE` file or tags in `.Rd`
  files. This ensures a consistent ordering across systems
  ([\#127](https://github.com/r-lib/roxygen2/issues/127)).

- Templates with extension `.r` are supported on case-sensitive file
  systems ([\#115](https://github.com/r-lib/roxygen2/issues/115)).
  Template variables now actually work
  ([\#160](https://github.com/r-lib/roxygen2/issues/160), thanks to
  [@bronaugh](https://github.com/bronaugh)).

- Suppress default aliases, format and usage with `@aliases NULL`,
  `@format NULL` and `@usage NULL`.

## roxygen2 2.2.2

CRAN release: 2011-12-01

- Correctly use keyword `datasets` not `dataset` (Fixes
  [\#60](https://github.com/r-lib/roxygen2/issues/60))

- Reference classes no longer given incorrect docType (data).

## roxygen2 2.2.1

CRAN release: 2011-11-19

- Use unicode escapes in test files so tests pass on all platforms.

- Work around bug in `gsub` in C locale by manually specifying
  [`Encoding()`](https://rdrr.io/r/base/Encoding.html).

## roxygen2 2.2

CRAN release: 2011-11-12

### New features

- Package docType will automatically add package alias, if needed.
  (Fixes [\#4](https://github.com/r-lib/roxygen2/issues/4))

- Data docType will automatically add `datasets` keyword, default usage,
  and default format. (Fixes
  [\#5](https://github.com/r-lib/roxygen2/issues/5)). Data docType
  automatically added to data objects.

- New `@encoding` tag for manually setting non-ASCII encodings when
  needed. (Fixes [\#7](https://github.com/r-lib/roxygen2/issues/7))

### Bug fixes

- `write.description()` now tries much harder to respect users’ original
  DESCRIPTION field formatting instead of forcibly re-wrapping certain
  fields at 60 characters.

- `@details` and `@description` now work correctly

- `@useDynLib` now works correctly:

  ``` R
   @useDynLib packageName routine1 routine2
  ```

  produces

  ``` R
   useDynLib(packageName, routine1)
   useDynLib(packageName, routine2)
  ```

  in the `NAMESPACE` file, instead of separate (wrong) useDynLib
  statements as before.

- All namespace import directives now behave in the same way as the
  export directives, producing multiple single directives instead one
  multiple directive: `@importClassesFrom pkg a b` now produces
  `importClassesFrom(pkg, a)` and `importClassesFrom(pkg, b)`

- In example files included with `@example` you can now use infix
  operators (e.g. %\*%) or other things with %, because they will be
  preceded by a backslash in the Rd file. This behaviour was already in
  place for examples directly included with `@examples`.

- Aliases are no longer quoted, and % is escaped with a backslash (Fixes
  [\#24](https://github.com/r-lib/roxygen2/issues/24)). Names also have
  % escaped (Fixes [\#50](https://github.com/r-lib/roxygen2/issues/50))

- Replacement functions (e.g. `foo<-`) now get correct usage statements:
  `foo() <- value` instead of `foo()<-value`. (Fixes
  [\#38](https://github.com/r-lib/roxygen2/issues/38))

- Functions with no arguments now correctly get usage statements (Fixes
  [\#35](https://github.com/r-lib/roxygen2/issues/35))

- Indentation in examples now preserved (Fixes
  [\#27](https://github.com/r-lib/roxygen2/issues/27))

- roxygen2 will replace characters that are not valid in filenames with
  a character substitute, e.g. `[]` becomes `sub`, `<-` becomes `set`
  (Fixes [\#6](https://github.com/r-lib/roxygen2/issues/6))

- Usage strings use non-breaking spaces to prevent string default values
  containing whitespace to be split across multiple lines. This may
  cause problems in the unlikely event that you have default value
  containing a non-breaking space (\`“”’) (Fixes
  [\#21](https://github.com/r-lib/roxygen2/issues/21))

- Functions with quoted names now get correct usage statements (Fixes
  [\#41](https://github.com/r-lib/roxygen2/issues/41))

- Objects that no longer exist are not documented (Fixes
  [\#42](https://github.com/r-lib/roxygen2/issues/42))

- Errors now display file name and line number of roxygen block to help
  you find the problem. Thanks to code contributions from Renaud
  Gaujoux. (Fixes [\#13](https://github.com/r-lib/roxygen2/issues/13))

- Documentation with no untagged text but with `@title`, `@description`
  and `@details` tags now produces correct output.

## roxygen2 2.1

CRAN release: 2011-07-29

### New features

- package dependencies loaded automatically

- added support for the `@source` tag

### Bug fixes

- `NAMESPACE` file no longer needs to exist

- `Collate` field in `DESCRIPTION` no longer needs to exist

- `=` now recognised as way of assigning functions

- `x$y <- function() {...}` no longer causes error

- `@example` no longer added extra new-lines.

- Correct directory normalisation under windows fixes broken test.

- A special thanks goes to Yihui Xie who contributed all of the fixes
  and improvements (bar one) in this version!

## roxygen2 2.0

CRAN release: 2011-07-23

### Major changes

- now works with run-time details to give more accurate output. This
  requires that the source code that roxygen is documenting be loaded
  prior to documentation. roxygen will attempt to do so, but you need to
  ensure required packages are loaded.

  Run-time data fixes some long standing bugs where roxygen couldn’t
  correctly figure out function usage. We are not aware of any cases
  where you still need to use the `@usage` tag.

- written in idiomatic R, and uses S3 instead of a homegrown class
  system.

- roclets build up an internal data structure instead of writing to disk
  directly. This means that you can now use the `@rdname` tag to merge
  documentation for multiple functions into one file, and that only
  unique namespace directives are written to `NAMESPACE` (which makes
  `@importFrom` much more useful).

- some features have been removed, and may or may not (based on your
  feedback) be reincluded. These include the callgraph roclet, and
  `R CMD roxygen`, which only worked on some systems.

- a templating system: use the `@template` tag to insert a `brew`
  template stored in `man-roxygen`. Template variables can be set using
  `@templateVar name value` and retrieved from within the template with
  `<%= name %>`

- extensive use of caching to make repeated runs as fast as possible. To
  clear caches and guarantee a complete rebuild, use `clear_caches()`.

- parsing of “introduction” (the text before the first tag) has changed.
  Now the title consists of the first paragraph (i.e. all text before
  the first empty line), the second paragraph is the description and all
  others are put in the details. Any component can be overridden with
  `@title`, `@description` and `@details` as appropriate.

### Minor changes

- `@name` is always output as an alias, even if `@aliases` are used.

- `@export` correctly uses `@method` to generate `S3method` namespace
  directive

### New tags

- `@rdname filename` sets the output filename (without extension). Use
  for functions non-alphanumeric functions (e.g. `[<-`) or if you want
  to document multiple functions in one file

- `@template templatename` includes a documentation template (see above)

- `@section Section title: contents` includes a section with any title.
  Don’t forget the colon! That separates the title of the section from
  its contents.

- `@description` and `@details` tags allow you to specify description
  and details components in a template

- `@family family name` automatically adds see-also cross-references
  between all functions in a family. A function can belong to multiple
  families.

- `@inheritParams name` allows you to inherit the documentation for
  parameters from another function, either within the current package
  (`function`) or in any other installed package (`package:function`).
  Currently only supports single inheritance (i.e. you can’t inherit
  from a function that inherits from another function), but you can have
  multiple [@inheritParams](https://github.com/inheritParams) tags.

- `@format` has been implemented; it existed in the roxygen package but
  was actually ignored
