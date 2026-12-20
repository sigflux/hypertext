#' A Variation of `base::list()`
#'
#' @param ... Objects /// Optional.
#'            These are the elements to be contained by the list.
#'            Can be named, unnamed, or a mix of the two.
#'
#' @return List with `...` as elements.
#'
#' @keywords internal
#'
#' @noRd
.list2 <- function(...) {
  ellipsis_length <- ...length()

  if (identical(ellipsis_length, 0L)) {
    return(list())
  }

  has_trailing_comma <- identical(
    substitute(expr = ...())[[ellipsis_length]],
    quote(expr = )
  )

  if (!has_trailing_comma) {
    return(list(...))
  }

  if (identical(ellipsis_length, 1L)) {
    return(list())
  }

  ellipsis_names <- ...names()[-ellipsis_length]
  ellipsis_length <- ellipsis_length - 1L

  out <- vector(mode = "list", length = ellipsis_length)

  for (idx in seq_len(ellipsis_length)) {
    value <- ...elt(idx)

    if (is.null(value)) {
      out[idx] <- list(NULL)
      next
    }

    out[[idx]] <- value
  }

  names(out) <- ellipsis_names

  out
}

# -- html escaping ---------------------------------------------------

#' Escape special HTML characters
#'
#' Replaces `&`, `<`, `>`, `"`, and `'` with their HTML entity equivalents.
#'
#' @param x String /// Required.
#'
#' @return String with HTML special characters escaped.
#'
#' @keywords internal
#'
#' @noRd
.escape_html <- function(x) {
  x <- gsub("&", "&amp;", x, fixed = TRUE)
  x <- gsub("<", "&lt;", x, fixed = TRUE)
  x <- gsub(">", "&gt;", x, fixed = TRUE)
  x <- gsub("\"", "&quot;", x, fixed = TRUE)
  x <- gsub("'", "&#39;", x, fixed = TRUE)
  x
}

# -- attribute rendering ---------------------------------------------

#' Render a named list of attributes to a single HTML attribute string
#'
#' - `NA` values produce boolean / valueless attributes (e.g. `disabled`).
#' - `NULL` values are silently dropped.
#' - `TRUE` produces a boolean attribute; `FALSE` drops it.
#' - Character vectors of length > 1 are collapsed with a space
#'   (handy for `class = c("a", "b")`).
#'
#' @param attrs Named list /// Required.
#'              Attribute values.
#'
#' @return String (leading space included when non-empty).
#'
#' @keywords internal
#'
#' @noRd
.render_attrs <- function(attrs) {
  if (length(attrs) == 0L) {
    return("")
  }

  parts <- character(0L)

  for (nm in names(attrs)) {
    val <- attrs[[nm]]

    # NULL -> skip
    if (is.null(val)) {
      next
    }

    # FALSE -> skip; TRUE -> boolean attribute
    if (isFALSE(val)) {
      next
    }

    if (isTRUE(val)) {
      parts <- c(parts, nm)
      next
    }

    # NA -> boolean / valueless attribute
    if (length(val) == 1L && is.na(val)) {
      parts <- c(parts, nm)
      next
    }

    # character / numeric vectors -> collapse with space, escape
    val <- paste(as.character(val), collapse = " ")
    val <- .escape_html(val)
    parts <- c(parts, paste0(nm, "=\"", val, "\""))
  }

  if (length(parts) == 0L) {
    return("")
  }

  parts <- paste(parts, collapse = " ")

  paste0(" ", parts)
}

# -- node constructors -----------------------------------------------

#' Construct a `hypertext.tag` node from a pre-collected `dots` list
#'
#' Internal helper shared by [tag()] and `.make_tag()`. Expects `tag_type`
#' to already be validated (`"normal"` or `"void"`).
#'
#' @param tag_name String /// Required.
#'                 The HTML element name.
#'
#' @param dots List /// Required.
#'             Already-collected attributes (named) and children (unnamed).
#'
#' @param tag_type String /// Required.
#'                 Validated tag type: `"normal"` or `"void"`.
#'
#' @return List of class `"hypertext.tag"`.
#'
#' @keywords internal
#'
#' @noRd
.new_tag <- function(
  tag_name,
  dots,
  tag_type
) {
  nms <- names(dots)
  if (is.null(nms)) {
    attrs <- list()
    children <- switch(
      EXPR = tag_type,
      normal = .flatten_children(dots),
      void = list()
    )
  } else {
    attrs_lgl <- nzchar(nms)
    attrs <- dots[attrs_lgl]
    children <- switch(
      EXPR = tag_type,
      # flatten any bare lists among children so users can splice
      normal = .flatten_children(dots[!attrs_lgl]),
      void = list()
    )
  }

  out <- list(
    tag = tag_name,
    attrs = attrs,
    children = children,
    tag_type = tag_type
  )
  class(out) <- "hypertext.tag"

  out
}

#' Create an HTML element node
#'
#' Low-level constructor. Named arguments become attributes; unnamed
#' arguments become children (text or nested nodes).
#'
#' @param tag_name String /// Required.
#'                 The HTML element name.
#'
#' @param ... Attributes (named) and children (unnamed) /// Optional.
#'
#' @param tag_type String /// Optional.
#'                 Either `"normal"` (default) for a standard
#'                 element with children, or `"void"` for a self-closing element
#'                 whose children are ignored.
#'
#' @return List of class `"hypertext.tag"` with components `tag`, `attrs`,
#'        `children`, and `tag_type`.
#'
#' @examples
#' # web component
#' tag(tag_name = "calcite-action-bar", layout = "horizontal")
#'
#' # custom element with children
#' tag(
#'   tag_name = "my-card",
#'   class = "shadow",
#'   tag(tag_name = "my-card-header", "Title"),
#'   tag(tag_name = "my-card-body", "Content")
#' )
#'
#' # custom void element
#' tag(tag_name = "my-icon", name = "home", tag_type = "void")
#' @export
tag <- function(
  tag_name,
  ...,
  tag_type = c("normal", "void")
) {
  tag_type <- match.arg(arg = tag_type)

  .new_tag(
    tag_name = tag_name,
    dots = list(...),
    tag_type = tag_type
  )
}

#' Create a tag list (sibling container)
#'
#' Useful when you want to collect sibling nodes into a single
#' object without wrapping them in a parent element.
#'
#' @param ... Tags, text, or other renderable objects /// Optional.
#'
#' @return A list of class `"hypertext.tag.list"`.
#'
#' @examples
#' tl <- tag_list(tags$p("one"), tags$p("two"))
#' render(tl)
#' @export
tag_list <- function(...) {
  dots <- .list2(...)

  children <- Filter(
    f = Negate(is.null),
    x = dots
  )
  class(children) <- c("hypertext.tag.list", "list")

  children
}

#' Mark a string as raw HTML
#'
#' Wraps one or more character strings so that [render()] outputs them
#' verbatim, **without** escaping HTML special characters.
#'
#' This is useful for injecting pre-rendered HTML, inline
#' `<script>`/`<style>` blocks, SVG markup, or any content that should
#' not be entity-escaped.
#'
#' @param ... Character strings of raw HTML /// Optional.
#'
#' @return A character vector of class `"hypertext.raw"`.
#'
#' @examples
#' raw_html("<script>alert('hi')</script>")
#' render(tags$div(raw_html("<em>already formatted</em>")))
#' @export
raw_html <- function(...) {
  out <- paste(..., collapse = "")
  class(out) <- "hypertext.raw"

  out
}

#' Render the `<!DOCTYPE html>` declaration
#'
#' Convenience wrapper around [raw_html()] that returns the
#' HTML5 document-type declaration. Useful when building a full page.
#'
#' @return A `"hypertext.raw"` object containing `<!DOCTYPE html>`.
#'
#' @examples
#' page <- tag_list(
#'   doctype(),
#'   tags$html(
#'     tags$head(tags$title("Home")),
#'     tags$body(tags$h1("Welcome"))
#'   )
#' )
#' render(page)
#' @export
doctype <- function() {
  raw_html("<!DOCTYPE html>")
}

#' Flatten children
#'
#' Recursively unpack plain lists (but not `hypertext.tag` or
#' `hypertext.tag.list` nodes) so users can pass
#' `list(tags$li("a"), tags$li("b"))` as a single child argument.
#'
#' @param x List of children /// Required.
#'
#' @return A flat list of children.
#'
#' @keywords internal
#'
#' @noRd
.flatten_children <- function(x) {
  n <- length(x)
  if (n == 0L) {
    return(list())
  }

  # fast path for single child (most leaf tags + tags$tbody(lapply(...)))
  if (n == 1L) {
    el <- .subset2(x, 1L)
    if (is.null(el)) {
      return(list())
    }

    if (is.list(el) && !is.object(el)) {
      return(.flatten_children(el))
    }

    return(list(el))
  }

  # fast path when already flat (no NULLs or plain lists)
  needs_flatten <- FALSE
  for (i in seq_len(n)) {
    el <- .subset2(x, i)
    if (is.null(el) || (is.list(el) && !is.object(el))) {
      needs_flatten <- TRUE
      break
    }
  }

  if (!needs_flatten) {
    if (!is.null(names(x))) {
      names(x) <- NULL
    }
    return(x)
  }

  # linear O(N) recursive flatten
  parts <- vector(mode = "list", length = n)
  for (i in seq_len(n)) {
    el <- .subset2(x, i)
    if (is.null(el)) {
      next
    }
    if (is.list(el) && !is.object(el)) {
      parts[[i]] <- .flatten_children(el)
    } else {
      parts[[i]] <- list(el)
    }
  }

  out <- unlist(parts, recursive = FALSE, use.names = FALSE)

  if (is.null(out)) list() else out
}

# -- flat rendering --------------------------------------------------

#' Attribute pieces for the flat renderer
#'
#' Same rules as `.render_attrs()`, but returns unjoined pieces as a list
#' to be flattened once by `.render_flat()`. Values that need escaping are
#' named `"ESC"` and escaped later in one batch.
#'
#' @param attrs Named list /// Required.
#'              Attribute values.
#'
#' @return List whose elements are character vectors or `NULL`, or `NULL`
#'         when `attrs` is empty.
#'
#' @keywords internal
#'
#' @noRd
.attr_pieces <- function(attrs) {
  n <- length(attrs)
  if (n == 0L) {
    return(NULL)
  }

  nms <- names(attrs)
  if (n == 1L) {
    val <- .subset2(attrs, 1L)
    if (
      is.character(val) &&
        !is.object(val) &&
        length(val) == 1L &&
        !is.na(val) &&
        is.null(names(val))
    ) {
      return(c(" ", nms, "=\"", ESC = val, "\""))
    }
  }

  out <- vector(mode = "list", length = n)

  for (i in seq_len(n)) {
    val <- .subset2(attrs, i)

    if (
      is.character(val) &&
        !is.object(val) &&
        length(val) == 1L &&
        !is.na(val) &&
        is.null(names(val))
    ) {
      out[[i]] <- c(" ", nms[[i]], "=\"", ESC = val, "\"")
      next
    }

    if (is.null(val)) {
      next
    }

    if (is.logical(val) && length(val) == 1L) {
      if (is.na(val) || val) {
        out[[i]] <- c(" ", nms[[i]])
      }
      next
    }

    if (length(val) == 1L && is.na(val)) {
      out[[i]] <- c(" ", nms[[i]])
      next
    }

    out[[i]] <- c(
      " ",
      nms[[i]],
      "=\"",
      ESC = paste(as.character(val), collapse = " "),
      "\""
    )
  }

  out
}

#' Walk a node tree into nested lists of HTML pieces
#'
#' Pieces named `"ESC"` are user text or attribute values that may need
#' HTML escaping. Unknown classes fall back to `render()` so user S3
#' methods keep working. Returning a nested list avoids `O(depth^2)`
#' copying during recursion; `.render_flat()` flattens the result once
#' with `unlist()`.
#'
#' @param x Node, text, raw HTML, or list of these /// Required.
#'
#' @return Nested list of character vectors (and `NULL`s), or a character
#'         vector.
#'
#' @keywords internal
#'
#' @noRd
.html_pieces <- function(x) {
  if (inherits(x, "hypertext.tag")) {
    tag_name <- .subset2(x, 1L)
    x_attrs <- .subset2(x, 2L)
    attrs <- if (length(x_attrs)) .attr_pieces(x_attrs)

    if (.subset2(x, 4L) == "void") {
      if (is.null(attrs)) {
        return(c("<", tag_name, " />"))
      }
      return(list("<", tag_name, attrs, " />"))
    }

    ch <- .subset2(x, 3L)
    n_ch <- length(ch)
    if (n_ch == 0L) {
      if (is.null(attrs)) {
        return(c("<", tag_name, "></", tag_name, ">"))
      }
      return(list("<", tag_name, attrs, "></", tag_name, ">"))
    }

    if (n_ch == 1L) {
      c1 <- .subset2(ch, 1L)
      if (
        is.character(c1) &&
          !is.object(c1) &&
          length(c1) == 1L &&
          is.null(names(c1))
      ) {
        if (is.null(attrs)) {
          return(c("<", tag_name, ">", ESC = c1, "</", tag_name, ">"))
        }
        return(list("<", tag_name, attrs, c(">", ESC = c1, "</", tag_name, ">")))
      }
      children <- .html_pieces(c1)
    } else {
      if (!is.null(names(ch))) {
        names(ch) <- NULL
      }
      children <- lapply(X = ch, FUN = .html_pieces)
    }

    return(list("<", tag_name, attrs, ">", children, "</", tag_name, ">"))
  }

  if (is.character(x) && !is.object(x)) {
    if (length(x) != 1L) {
      stop(
        "text children must be length 1, got length ",
        length(x),
        call. = FALSE
      )
    }
    if (!is.null(names(x))) {
      names(x) <- NULL
    }
    return(c(ESC = x))
  }

  if (inherits(x, "hypertext.raw")) {
    return(as.character(x))
  }

  if (inherits(x, "hypertext.tag.list") || (is.list(x) && !is.object(x))) {
    if (!is.null(names(x))) {
      names(x) <- NULL
    }
    return(lapply(X = x, FUN = .html_pieces))
  }

  if (is.null(x)) {
    return(NULL)
  }

  if (is.atomic(x) && !is.object(x)) {
    if (length(x) != 1L) {
      stop(
        "text children must be length 1, got length ",
        length(x),
        call. = FALSE
      )
    }
    return(c(ESC = as.character(x)))
  }

  unname(render(x))
}

#' Render a node tree in one pass: walk, flatten once, batch-escape, collapse
#'
#' Only `ESC` pieces that actually contain a special character are
#' passed to `.escape_html()`.
#'
#' @param x Node, text, raw HTML, or list of these /// Required.
#'
#' @return String.
#'
#' @keywords internal
#'
#' @noRd
.render_flat <- function(x) {
  out <- unlist(.html_pieces(x))
  if (is.null(out)) {
    return("")
  }
  esc <- names(out) == "ESC"
  esc[esc] <- grepl("[&<>\"']", out[esc], perl = TRUE)
  out[esc] <- .escape_html(out[esc])
  paste(out, collapse = "")
}

# -- rendering -------------------------------------------------------

.maybe_write <- function(
  html,
  file = "",
  write_mode = c("overwrite", "append")
) {
  if (identical(file, "")) {
    return(html)
  }

  write_mode <- match.arg(arg = write_mode)

  cat(
    html,
    file = file,
    append = identical(write_mode, "append")
  )

  invisible(html)
}

#' Render an HTML node tree to a character string
#'
#' Converts a `hypertext.tag` object (and all its descendants) into an HTML
#' string. Text children are escaped; nested `hypertext.tag` children are
#' rendered recursively.
#'
#' When `file` is provided, the rendered HTML is written to the specified
#' file via [cat()] and the HTML string is returned
#' invisibly.
#'
#' @param x `hypertext.tag` object, a string, or a list of these /// Required.
#'
#' @param file String /// Optional.
#'            Path to file to print to.
#'
#' @param write_mode String /// Optional.
#'                   Either "overwrite" (default) which overwrites the contents
#'                   of `file`, or "append" which appends the HTML string to
#'                   `file`.
#'
#' @param ... Further arguments passed from or to other methods.
#'
#' @return A single character string of HTML.
#'
#' @examples
#' page <- tags$html(
#'   tags$head(
#'     tags$title("Home")
#'   ),
#'   tags$body(
#'     tags$h1("Welcome")
#'   )
#' )
#'
#' # return HTML as a string:
#' render(page)
#'
#' \dontrun{
#'   # write to a file:
#'   render(page, file = "index.html")
#' }
#'
#' @export
render <- function(
  x,
  ...
) {
  UseMethod("render")
}

#' @rdname render
#' @export
render.hypertext.tag <- function(
  x,
  file = "",
  write_mode = c("overwrite", "append"),
  ...
) {
  html <- .render_flat(x)

  .maybe_write(html = html, file = file, write_mode = write_mode)
}

#' @rdname render
#' @export
render.default <- function(
  x,
  file = "",
  write_mode = c("overwrite", "append"),
  ...
) {
  html <- .escape_html(as.character(x))

  .maybe_write(html = html, file = file, write_mode = write_mode)
}

#' @rdname render
#' @export
render.hypertext.raw <- function(
  x,
  file = "",
  write_mode = c("overwrite", "append"),
  ...
) {
  html <- as.character(x)

  .maybe_write(html = html, file = file, write_mode = write_mode)
}

#' @rdname render
#' @export
render.list <- function(
  x,
  file = "",
  write_mode = c("overwrite", "append"),
  ...
) {
  html <- .render_flat(x)

  .maybe_write(html = html, file = file, write_mode = write_mode)
}

# -- print method ----------------------------------------------------

.html_indent <- function(
  level,
  indent
) {
  paste(
    rep(x = " ", times = level * indent),
    collapse = ""
  )
}

.format_html <- function(
  x,
  level = 0L,
  indent = 2L
) {
  pad <- .html_indent(level = level, indent = indent)

  if (inherits(x, "hypertext.raw")) {
    return(
      paste0(pad, as.character(x))
    )
  }

  if (!inherits(x, "hypertext.tag")) {
    if (inherits(x, "hypertext.tag.list") || is.list(x)) {
      parts <- vapply(
        X = x,
        FUN = .format_html,
        FUN.VALUE = character(1L),
        level = level,
        indent = indent
      )

      return(
        paste(parts, collapse = "\n")
      )
    }

    return(
      paste0(
        pad,
        .escape_html(as.character(x))
      )
    )
  }

  attr_str <- .render_attrs(x$attrs)
  is_void <- identical(x$tag_type, "void")

  if (is_void) {
    return(
      paste0(pad, "<", x$tag, attr_str, " />")
    )
  }

  opening <- paste0(pad, "<", x$tag, attr_str, ">")
  closing <- paste0("</", x$tag, ">")

  if (length(x$children) == 0L) {
    return(
      paste0(opening, closing)
    )
  }

  has_nested_children <- isTRUE(
    any(
      vapply(
        X = x$children,
        FUN = inherits,
        FUN.VALUE = logical(1L),
        what = c("hypertext.tag", "hypertext.tag.list")
      )
    )
  )

  if (!has_nested_children) {
    inner <- paste(
      vapply(
        X = x$children,
        FUN = render,
        FUN.VALUE = character(1L)
      ),
      collapse = ""
    )

    return(
      paste0(opening, inner, "</", x$tag, ">")
    )
  }

  closing <- paste0(pad, closing)

  children <- vapply(
    X = x$children,
    FUN = .format_html,
    FUN.VALUE = character(1L),
    level = level + 1L,
    indent = indent
  )

  paste(c(opening, children, closing), collapse = "\n")
}

#' @export
print.hypertext.tag <- function(
  x,
  ...
) {
  cat(
    .format_html(x),
    "\n",
    sep = ""
  )

  invisible(x)
}

#' @export
print.hypertext.tag.list <- print.hypertext.tag

#' @export
print.hypertext.raw <- print.hypertext.tag

# -- tag factory helpers ---------------------------------------------

#' Create a tag function
#'
#' @param tag_name String /// Required.
#'                 Name of the tag.
#'
#' @param tag_type String /// Optional.
#'                 Either "normal" (default) for a normal HTML tag
#'                 or "void" for a self-closing HTML tag.
#'
#' @return Function.
#'
#' @keywords internal
#'
#' @noRd
.make_tag <- function(
  tag_name,
  tag_type = c("normal", "void")
) {
  force(tag_name)
  tag_type <- match.arg(arg = tag_type)

  function(...) {
    .new_tag(
      tag_name = tag_name,
      dots = .list2(...),
      tag_type = tag_type
    )
  }
}

# -- the `tags` list -------------------------------------------------

#' HTML and SVG tag functions
#'
#' A named list of functions, one per HTML and SVG element. Access individual
#' tags with `tags$div(...)`, `tags$p(...)`, `tags$svg(...)`, etc.
#'
#' Named arguments become HTML attributes; unnamed arguments become
#' child nodes or text content.
#'
#' @section Boolean / valueless attributes:
#' Pass `NA` or `TRUE` as the attribute value to produce a valueless
#' attribute (e.g. `disabled`). `FALSE` or `NULL` suppresses the
#' attribute entirely.
#'
#' @section Multi-value attributes:
#' Character vectors of length > 1 are collapsed with a space, so
#' `class = c("a", "b")` renders as `class="a b"`.
#'
#' @examples
#' tags$p(class = "lead", "Hello, world!")
#' render(tags$div(id = "app", tags$h1("Title")))
#' @export
tags <- list(
  # -- document metadata & root ------------------------------------
  html = .make_tag("html"),
  head = .make_tag("head"),
  body = .make_tag("body"),
  title = .make_tag("title"),
  base = .make_tag("base", tag_type = "void"),
  link = .make_tag("link", tag_type = "void"),
  meta = .make_tag("meta", tag_type = "void"),
  style = .make_tag("style"),
  script = .make_tag("script"),
  noscript = .make_tag("noscript"),

  # -- sectioning & landmarks --------------------------------------
  header = .make_tag("header"),
  footer = .make_tag("footer"),
  nav = .make_tag("nav"),
  main = .make_tag("main"),
  section = .make_tag("section"),
  article = .make_tag("article"),
  aside = .make_tag("aside"),
  address = .make_tag("address"),
  hgroup = .make_tag("hgroup"),
  search = .make_tag("search"),

  # -- headings ----------------------------------------------------
  h1 = .make_tag("h1"),
  h2 = .make_tag("h2"),
  h3 = .make_tag("h3"),
  h4 = .make_tag("h4"),
  h5 = .make_tag("h5"),
  h6 = .make_tag("h6"),

  # -- block text content ------------------------------------------
  div = .make_tag("div"),
  p = .make_tag("p"),
  blockquote = .make_tag("blockquote"),
  pre = .make_tag("pre"),
  figure = .make_tag("figure"),
  figcaption = .make_tag("figcaption"),
  hr = .make_tag("hr", tag_type = "void"),

  # -- inline text semantics ---------------------------------------
  a = .make_tag("a"),
  abbr = .make_tag("abbr"),
  b = .make_tag("b"),
  bdi = .make_tag("bdi"),
  bdo = .make_tag("bdo"),
  br = .make_tag("br", tag_type = "void"),
  cite = .make_tag("cite"),
  code = .make_tag("code"),
  data = .make_tag("data"),
  dfn = .make_tag("dfn"),
  em = .make_tag("em"),
  i = .make_tag("i"),
  kbd = .make_tag("kbd"),
  mark = .make_tag("mark"),
  q = .make_tag("q"),
  rp = .make_tag("rp"),
  rt = .make_tag("rt"),
  ruby = .make_tag("ruby"),
  s = .make_tag("s"),
  samp = .make_tag("samp"),
  small = .make_tag("small"),
  span = .make_tag("span"),
  strong = .make_tag("strong"),
  sub = .make_tag("sub"),
  sup = .make_tag("sup"),
  time = .make_tag("time"),
  u = .make_tag("u"),
  var = .make_tag("var"),
  wbr = .make_tag("wbr", tag_type = "void"),
  del = .make_tag("del"),
  ins = .make_tag("ins"),

  # -- lists -------------------------------------------------------
  ul = .make_tag("ul"),
  ol = .make_tag("ol"),
  li = .make_tag("li"),
  dl = .make_tag("dl"),
  dt = .make_tag("dt"),
  dd = .make_tag("dd"),
  menu = .make_tag("menu"),

  # -- tables ------------------------------------------------------
  table = .make_tag("table"),
  caption = .make_tag("caption"),
  colgroup = .make_tag("colgroup"),
  col = .make_tag("col", tag_type = "void"),
  thead = .make_tag("thead"),
  tbody = .make_tag("tbody"),
  tfoot = .make_tag("tfoot"),
  tr = .make_tag("tr"),
  th = .make_tag("th"),
  td = .make_tag("td"),

  # -- forms -------------------------------------------------------
  form = .make_tag("form"),
  fieldset = .make_tag("fieldset"),
  legend = .make_tag("legend"),
  label = .make_tag("label"),
  input = .make_tag("input", tag_type = "void"),
  button = .make_tag("button"),
  select = .make_tag("select"),
  option = .make_tag("option"),
  optgroup = .make_tag("optgroup"),
  datalist = .make_tag("datalist"),
  textarea = .make_tag("textarea"),
  output = .make_tag("output"),
  progress = .make_tag("progress"),
  meter = .make_tag("meter"),

  # -- media & embedded content ------------------------------------
  img = .make_tag("img", tag_type = "void"),
  picture = .make_tag("picture"),
  source = .make_tag("source", tag_type = "void"),
  audio = .make_tag("audio"),
  video = .make_tag("video"),
  track = .make_tag("track", tag_type = "void"),
  map = .make_tag("map"),
  area = .make_tag("area", tag_type = "void"),
  iframe = .make_tag("iframe"),
  embed = .make_tag("embed", tag_type = "void"),
  object = .make_tag("object"),
  param = .make_tag("param", tag_type = "void"),
  canvas = .make_tag("canvas"),
  svg = .make_tag("svg"),
  math = .make_tag("math"),

  # -- svg: basic shapes -------------------------------------------
  circle = .make_tag("circle"),
  ellipse = .make_tag("ellipse"),
  line = .make_tag("line"),
  path = .make_tag("path"),
  polygon = .make_tag("polygon"),
  polyline = .make_tag("polyline"),
  rect = .make_tag("rect"),

  # -- svg: structural ---------------------------------------------
  g = .make_tag("g"),
  defs = .make_tag("defs"),
  symbol = .make_tag("symbol"),
  use = .make_tag("use"),
  switch = .make_tag("switch"),

  # -- svg: text ---------------------------------------------------
  text = .make_tag("text"),
  tspan = .make_tag("tspan"),
  textPath = .make_tag("textPath"),

  # -- svg: gradients ----------------------------------------------
  linearGradient = .make_tag("linearGradient"),
  radialGradient = .make_tag("radialGradient"),
  stop = .make_tag("stop"),

  # -- svg: filters ------------------------------------------------
  filter = .make_tag("filter"),
  feBlend = .make_tag("feBlend"),
  feColorMatrix = .make_tag("feColorMatrix"),
  feComponentTransfer = .make_tag("feComponentTransfer"),
  feComposite = .make_tag("feComposite"),
  feConvolveMatrix = .make_tag("feConvolveMatrix"),
  feDiffuseLighting = .make_tag("feDiffuseLighting"),
  feDisplacementMap = .make_tag("feDisplacementMap"),
  feDistantLight = .make_tag("feDistantLight"),
  feDropShadow = .make_tag("feDropShadow"),
  feFlood = .make_tag("feFlood"),
  feFuncA = .make_tag("feFuncA"),
  feFuncB = .make_tag("feFuncB"),
  feFuncG = .make_tag("feFuncG"),
  feFuncR = .make_tag("feFuncR"),
  feGaussianBlur = .make_tag("feGaussianBlur"),
  feImage = .make_tag("feImage"),
  feMerge = .make_tag("feMerge"),
  feMergeNode = .make_tag("feMergeNode"),
  feMorphology = .make_tag("feMorphology"),
  feOffset = .make_tag("feOffset"),
  fePointLight = .make_tag("fePointLight"),
  feSpecularLighting = .make_tag("feSpecularLighting"),
  feSpotLight = .make_tag("feSpotLight"),
  feTile = .make_tag("feTile"),
  feTurbulence = .make_tag("feTurbulence"),

  # -- svg: animation ----------------------------------------------
  animate = .make_tag("animate"),
  animateMotion = .make_tag("animateMotion"),
  animateTransform = .make_tag("animateTransform"),
  mpath = .make_tag("mpath"),
  set = .make_tag("set"),

  # -- svg: other --------------------------------------------------
  clipPath = .make_tag("clipPath"),
  desc = .make_tag("desc"),
  foreignObject = .make_tag("foreignObject"),
  image = .make_tag("image"),
  marker = .make_tag("marker"),
  mask = .make_tag("mask"),
  metadata = .make_tag("metadata"),
  pattern = .make_tag("pattern"),
  view = .make_tag("view"),

  # -- interactive / scripting -------------------------------------
  details = .make_tag("details"),
  summary = .make_tag("summary"),
  dialog = .make_tag("dialog"),
  template = .make_tag("template"),
  slot = .make_tag("slot")
)
