# hypertext 2.0.0

## Breaking changes

- `render()` is now a plain function rather than an S3 generic; `render.hypertext.tag()`, `render.hypertext.raw()`, `render.list()`, and `render.default()` have been removed. `render()` directly supports `hypertext.tag`, `hypertext.raw`, `hypertext.tag.list`, plain lists (and S3 `"list"` subclasses), `NULL`, and length-1 scalar values (including `Date`, `factor`, `POSIXct`, and `I()` via `as.character()`).

## Performance & internals

- Rewrote core internals in dependency-free C (`src/render.c`, `src/tags.c`, `src/init.c`):
  - Single-pass HTML renderer (`render()`) writing directly into a stack-backed growable buffer with inline UTF-8-safe HTML escaping (~140x–210x faster rendering than v1.4.0).
  - Direct `.External2()` tag and `tag_list()` constructors with native C trailing-comma support (now also in `tag()`) and linear O(N) child flattening (~8x–9x faster tag construction; ~15x–20x faster end-to-end on real multi-page sites, and >250x faster on wide 4,000-row tables).
  - Vectorised C HTML escaping, shared attribute rendering, and C pretty-printing (`print()`) reusing the same buffer and node validation (~120x–155x faster formatting than the R implementation).
- Added John Coene (`@JohnCoene`) as a contributor for initial rendering vectorisation work (#20).

## Bug fixes & improvements

- `render()` and `print()` now share the same C attribute writer so duplicate attribute names render consistently.
- `tags$*()` no longer collides when user-supplied HTML attributes are named `tag_name` or `tag_type`.
- Plain `list` children containing `NULL` elements (e.g. `render(list(NULL))`) now drop `NULL` consistently across all R versions.
- S3 subclasses of `"list"` render cleanly without infinite recursion.
- Non-scalar S3 atomic children (e.g. `factor(c("a", "b"))`, `as.Date(c(...))`) now error cleanly instead of silently concatenating.
- Added C stack-overflow checks (`R_CheckStack()`) and malformed-tag validation for safe use in long-running web servers.

# hypertext 1.4.0

- Added pretty-printing `print()` methods for `hypertext.tag`, `hypertext.tag.list`, and `hypertext.raw` objects (#18).
- Removed unused internal `.void_elements` vector (#17).
- Replaced native pipe usage with nested calls for broader R version compatibility.
- Migrated documentation site to Quarto.

# hypertext 1.3.0

- Added SVG element constructors to `tags` (#16).
- Simplified internal `.list2()` to avoid capturing the parse tree (#14).
- Added documentation site and articles on components and SVG usage.

# hypertext 1.2.0

- Allowed trailing commas in `tags$*()` and `tag_list()` via internal `.list2()` (#12).
- Handled `NULL` children silently in `tag()` and `tags$*()`.

# hypertext 1.1.0

- Added `tag()` for creating custom HTML elements and web components (#6).
- Added `file` and `write_mode` (`"overwrite"` / `"append"`) arguments to `render()` for writing HTML directly to a file or connection (#7).
- Added `tag_list()` for grouping sibling nodes without a wrapper element (#8).
- Added `raw_html()` for inserting unescaped HTML and `doctype()` for the `<!DOCTYPE html>` declaration (#9).

# hypertext 1.0.0

- Initial CRAN release.
- Added `tags` HTML element constructors, `render()`, automatic HTML entity escaping, boolean/valueless attributes (`TRUE`/`NA`), omitted attributes (`FALSE`/`NULL`), and space-collapsed multi-value attributes.
