test_that("print.hypertext.tag outputs leaf HTML to console", {
  node <- tags$p("hello")
  expect_output(print(node), "<p>hello</p>")
})

test_that("print.hypertext.tag pretty prints nested HTML", {
  node <- tags$html(
    tags$head(
      tags$title("hypertext")
    ),
    tags$body(
      tags$h1("Hello"),
      tags$p(class = c("lead", "mb-2"), "Server-side HTML."),
      tags$input(type = "text", placeholder = "enter your nickname"),
      tags$button("Click")
    )
  )

  expect_equal(
    capture.output(print(node)),
    c(
      "<html>",
      "  <head>",
      "    <title>hypertext</title>",
      "  </head>",
      "  <body>",
      "    <h1>Hello</h1>",
      "    <p class=\"lead mb-2\">Server-side HTML.</p>",
      "    <input type=\"text\" placeholder=\"enter your nickname\" />",
      "    <button>Click</button>",
      "  </body>",
      "</html>"
    )
  )
})

test_that("print.hypertext.tag pretty prints mixed text and nested children", {
  node <- tags$p("Hello ", tags$strong("world"), "!")

  expect_equal(
    capture.output(print(node)),
    c(
      "<p>",
      "  Hello ",
      "  <strong>world</strong>",
      "  !",
      "</p>"
    )
  )
})

test_that("print.hypertext.tag pretty prints custom tag trees", {
  page <- tags$div(
    class = "app",
    tag(
      tag_name = "calcite-shell",
      tag(
        tag_name = "calcite-shell-panel",
        slot = "panel-start",
        tag(
          tag_name = "calcite-action-bar",
          tag(
            tag_name = "calcite-action",
            text = "Layers",
            icon = "layers"
          ),
          tag(
            tag_name = "calcite-action",
            text = "Basemaps",
            icon = "basemap"
          )
        )
      ),
      tags$div(id = "map")
    )
  )

  expect_equal(
    capture.output(print(page)),
    c(
      "<div class=\"app\">",
      "  <calcite-shell>",
      "    <calcite-shell-panel slot=\"panel-start\">",
      "      <calcite-action-bar>",
      "        <calcite-action text=\"Layers\" icon=\"layers\"></calcite-action>",
      "        <calcite-action text=\"Basemaps\" icon=\"basemap\"></calcite-action>",
      "      </calcite-action-bar>",
      "    </calcite-shell-panel>",
      "    <div id=\"map\"></div>",
      "  </calcite-shell>",
      "</div>"
    )
  )
})

test_that("print.hypertext.tag returns the node invisibly", {
  node <- tags$div("test")
  result <- withVisible(print(node))
  expect_false(result$visible)
  expect_identical(result$value, node)
})

test_that("print.hypertext.tag appends a newline without extra spaces", {
  node <- tags$span("x")
  output <- capture.output(print(node))
  expect_equal(output, "<span>x</span>")
})


test_that("print.hypertext.tag.list formats doctype and sibling elements", {
  page <- tag_list(
    doctype(),
    tags$html(
      tags$body(tags$h1("hi"))
    )
  )

  expect_equal(
    capture.output(print(page)),
    c(
      "<!DOCTYPE html>",
      "<html>",
      "  <body>",
      "    <h1>hi</h1>",
      "  </body>",
      "</html>"
    )
  )
})

test_that("print.hypertext.raw outputs unescaped HTML", {
  node <- raw_html("<em>raw</em>")
  expect_equal(capture.output(print(node)), "<em>raw</em>")

  wrapped <- tags$div(raw_html("<svg></svg>"))
  expect_equal(capture.output(print(wrapped)), "<div><svg></svg></div>")
})

test_that("print handles NULL inside nested plain lists consistently with render()", {
  tl <- tag_list(
    tags$p("one"),
    list(NULL, tags$p("two"), NULL)
  )

  expect_equal(
    capture.output(print(tl)),
    c("<p>one</p>", "<p>two</p>")
  )
})

test_that("print escapes HTML in text children and supports scalar S3 objects", {
  node <- tags$div(
    tags$p("<script>&\"'"),
    as.Date("2026-01-01"),
    factor("ok")
  )

  expect_equal(
    capture.output(print(node)),
    c(
      "<div>",
      "  <p>&lt;script&gt;&amp;&quot;&#39;</p>",
      "  2026-01-01",
      "  ok",
      "</div>"
    )
  )
})

test_that(".format_html() supports custom level and indent", {
  node <- tags$div(tags$p("hi"))
  expect_equal(
    .format_html(node, level = 1L, indent = 4L),
    "    <div>\n        <p>hi</p>\n    </div>"
  )
})
