# ghmd2html

[![R-CMD-check](https://github.com/alekrutkowski/ghmd2html/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/alekrutkowski/ghmd2html/actions/workflows/R-CMD-check.yaml)

`ghmd2html` is a small one-function R package for converting GitHub-flavoured Markdown to standalone HTML. The exported function is:

```r
gitHubFlavouredMarkdownToHtml()
```

The converter core is implemented in self-contained C and is called through `.Call()`. It does not shell out to Pandoc or any other external program, so the package remains lightweight and suitable for Linux, Windows with Rtools, and macOS builds.

## Features

The C renderer implements a pragmatic GitHub-flavoured Markdown subset aimed at fast README and report rendering:

- headings with GitHub-style slug IDs and duplicate suffixes
- fenced and indented code blocks
- pipe tables with left, centre, and right alignment
- ordered and unordered lists
- task lists with disabled checkboxes and visible bullet markers
- blockquotes and GitHub alert blocks: `NOTE`, `TIP`, `IMPORTANT`, `WARNING`, and `CAUTION`
- inline code, bold, italic, strikethrough, links, images, autolinks, and email autolinks
- GitHub-style colour chips in inline code for hex, `rgb()`, `rgba()`, `hsl()`, and `hsla()` values
- inline math, display math, and `math` fences rendered through MathJax in the standalone HTML document
- Mermaid, GeoJSON, TopoJSON, and grey shaded ASCII STL fence widgets
- an RStudio addin for rendering the currently active saved Markdown file
- a standalone HTML document with GitHub-like CSS and bundled widget bootstrapping

## Installation

From a source tarball:

```r
install.packages("ghmd2html_0.1.3.tar.gz", repos = NULL, type = "source")
```

From a local checkout:

```sh
R CMD INSTALL ghmd2html
```

From GitHub after publication:

```r
# install.packages("remotes")
remotes::install_github("alekrutkowski/ghmd2html")
```

On Windows, install Rtools matching your R version first, then use the same command.

## Usage

Convert a Markdown file and write `README.md.html` next to it:

```r
library(ghmd2html)

gitHubFlavouredMarkdownToHtml(
  markdown_input_path = "README.md",
  open_html = TRUE
)
```

Convert a character vector without writing a file:

```r
html <- gitHubFlavouredMarkdownToHtml(
  markdown_text = c(
    "# Demo",
    "",
    "> [!NOTE]",
    "> Alerts are rendered as GitHub-style alert blocks.",
    "",
    "- [x] implemented in C",
    "- [ ] improve the world"
  ),
  html_output_file = FALSE
)
```

Write an HTML file from text:

```r
html <- gitHubFlavouredMarkdownToHtml(
  markdown_text = "# Hello\n\nVisit https://github.com.",
  html_output_path = "hello.html",
  html_output_file = TRUE,
  open_html = FALSE
)
attr(html, "html_output_path")
```

## RStudio addin

After installing the package in RStudio, the Addins menu contains **Render Active Markdown to HTML**. The addin calls the same exported function with no Markdown arguments:

```r
gitHubFlavouredMarkdownToHtml()
```

In addin mode, the function reads the active editor tab, verifies that it is a saved Markdown file, renders the current editor contents, writes the HTML to `paste0(active_file_path, ".html")`, and opens it in the default web browser. Unsaved edits in the active source tab are included in the HTML output. Supported active-file extensions are `.md`, `.markdown`, `.mdown`, `.mkd`, and `.gfm`.

If the active file is not Markdown, the function displays a message and does not attempt conversion.

## API

```r
gitHubFlavouredMarkdownToHtml(
  markdown_input_path = NULL,
  markdown_text = NULL,
  html_output_file = TRUE,
  html_output_path = NULL,
  open_html = TRUE
)
```

For ordinary programmatic use, provide exactly one of `markdown_input_path` and `markdown_text`. Leave both as `NULL` only for RStudio addin mode. If `html_output_file = TRUE` and `markdown_input_path` is used, the default output path is `paste0(markdown_input_path, ".html")`. If `markdown_text` is used and a file should be written, supply `html_output_path`.

## Notes on fidelity

GitHub’s production Markdown renderer is large and evolves over time. This package focuses on a fast, dependency-free C implementation of common GitHub-flavoured Markdown behaviour and the GitHub-specific post-processing represented in the bundled editor reference. It is intended for local rendering, package documentation workflows, CI previews, and lightweight report export.

## Repository layout

```text
R/ghmd2html.R                  R wrapper, addin mode, and argument validation
src/ghmd2html.c                self-contained C converter and R registration
inst/rstudio/addins.dcf        RStudio addin registration
inst/reference/index.html      reference editor used for conversion parity
man/*.Rd                       traditional R help page
README.md                      package overview
NEWS.md                        release notes
tests/testthat/                regression tests
.github/workflows/             GitHub Actions R CMD check workflow
```

Run standard checks locally:

```sh
R CMD build ghmd2html
R CMD check ghmd2html_0.1.3.tar.gz
```

## License

MIT.
