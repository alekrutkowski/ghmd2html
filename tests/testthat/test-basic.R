test_that("markdown_text renders common GitHub features", {
  html <- gitHubFlavouredMarkdownToHtml(
    markdown_text = c(
      "# Title",
      "",
      "> [!NOTE]",
      "> Useful information.",
      "",
      "> [!TIP]",
      "> Helpful advice.",
      "",
      "> [!IMPORTANT]",
      "> Key information.",
      "",
      "> [!WARNING]",
      "> Urgent information.",
      "",
      "> [!CAUTION]",
      "> Risk information.",
      "",
      "- [x] task",
      "",
      "| a | b |",
      "| :- | -: |",
      "| 1 | 2 |",
      "",
      "`#0969DA` and ~~old~~",
      "",
      "Inline math $x^2$.",
      "",
      "```math",
      "\\sqrt{2}",
      "```",
      "",
      "```mermaid",
      "graph TD",
      "  A --> B",
      "```",
      "",
      "```geojson",
      "{\"type\":\"FeatureCollection\",\"features\":[]}",
      "```",
      "",
      "```topojson",
      "{\"type\":\"Topology\",\"objects\":{\"x\":{\"type\":\"GeometryCollection\",\"geometries\":[]}},\"arcs\":[]}",
      "```",
      "",
      "```stl",
      "solid tri",
      "facet normal 0 0 0",
      "outer loop",
      "vertex 0 0 0",
      "vertex 1 0 0",
      "vertex 0 1 0",
      "endloop",
      "endfacet",
      "endsolid tri",
      "```"
    ),
    html_output_file = FALSE
  )
  expect_type(html, "character")
  expect_length(html, 1)
  expect_match(html, "<h1 id=\\\"title\\\">")
  expect_equal(lengths(regmatches(html, gregexpr("markdown-alert markdown-alert-", html, fixed = TRUE))), 5L)
  expect_match(html, "markdown-alert-note")
  expect_match(html, "markdown-alert-tip")
  expect_match(html, "markdown-alert-important")
  expect_match(html, "markdown-alert-warning")
  expect_match(html, "markdown-alert-caution")
  expect_false(grepl("\\[!TIP\\]", html))
  expect_match(html, "task-list-item-checkbox")
  expect_match(html, "list-style-type:disc", fixed = TRUE)
  expect_match(html, "<table>")
  expect_match(html, "ColorPreview")
  expect_match(html, "<del>old</del>")
  expect_match(html, "stlCanvas")
  expect_match(html, "fillStyle='#8c959f'", fixed = TRUE)
  expect_match(html, "strokeStyle='#57606a'", fixed = TRUE)
  expect_false(grepl("fillStyle='#2f81f7'", html, fixed = TRUE))
  expect_match(html, "data-ghmd-diagram=\"topojson\"")
  expect_match(html, "data-ghmd-diagram=\"geojson\"")
  expect_match(html, "<div class=\"mermaid\">")
  expect_match(html, "math-display")
  expect_match(html, "MathJax")
  expect_match(html, "octicon-info")
})

test_that("path and text are mutually exclusive", {
  expect_error(
    gitHubFlavouredMarkdownToHtml(
      markdown_input_path = "README.md",
      markdown_text = "# hi",
      html_output_file = FALSE
    ),
    "provide at most one"
  )
})

test_that("compact consecutive alerts are split into separate blocks", {
  html <- gitHubFlavouredMarkdownToHtml(
    markdown_text = c(
      "> [!NOTE]",
      "> note body",
      "> [!TIP]",
      "> tip body"
    ),
    html_output_file = FALSE
  )
  expect_equal(lengths(regmatches(html, gregexpr("markdown-alert markdown-alert-", html, fixed = TRUE))), 2L)
  expect_match(html, "markdown-alert-note")
  expect_match(html, "markdown-alert-tip")
  expect_false(grepl("\\[!TIP\\]", html))
})

test_that("file rendering writes an HTML file with a path attribute", {
  md <- tempfile(fileext = ".md")
  writeLines(c("# File demo", "", "- [x] from disk"), md, useBytes = TRUE)
  html <- gitHubFlavouredMarkdownToHtml(
    markdown_input_path = md,
    html_output_file = TRUE,
    open_html = FALSE
  )
  out <- paste0(md, ".html")
  expect_true(file.exists(out))
  expect_identical(attr(html, "html_output_path"), normalizePath(out, winslash = "/", mustWork = TRUE))
  expect_match(readChar(out, file.info(out)$size, useBytes = TRUE), "File demo")
})

test_that("RStudio addin registration is present and points to the exported function", {
  addins <- system.file("rstudio", "addins.dcf", package = "ghmd2html")
  expect_true(file.exists(addins))
  dcf <- read.dcf(addins)
  expect_true("Render Active Markdown to HTML" %in% dcf[, "Name"])
  expect_true("gitHubFlavouredMarkdownToHtml" %in% dcf[, "Binding"])
  expect_true("false" %in% tolower(dcf[, "Interactive"]))
})

test_that("no-argument mode reports outside an active RStudio document", {
  skip_if(requireNamespace("rstudioapi", quietly = TRUE) && isTRUE(rstudioapi::isAvailable()))
  expect_message(
    out <- gitHubFlavouredMarkdownToHtml(html_output_file = FALSE, open_html = FALSE),
    "cannot be used"
  )
  expect_null(out)
})
