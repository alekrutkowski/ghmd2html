#' Convert GitHub-flavoured Markdown to HTML
#'
#' `gitHubFlavouredMarkdownToHtml()` converts Markdown text or a Markdown file
#' to a standalone HTML document. The Markdown parser is implemented in the
#' package C source and does not call external programs such as Pandoc.
#' The generated standalone document includes GitHub alert styling, MathJax
#' math rendering, Mermaid diagrams, GeoJSON/TopoJSON map widgets, and an
#' grey shaded ASCII STL canvas viewer, matching the post-processing behaviour
#' of the bundled reference editor while preserving visible bullet markers in
#' task lists.
#'
#' When called with no `markdown_input_path` and no `markdown_text` from the
#' RStudio Addins menu, the function renders the currently active saved
#' Markdown document. The current editor contents are used, so unsaved edits in
#' that source tab are included in the generated HTML. If the active document is
#' not a Markdown file, a message is displayed and no conversion is attempted.
#'
#' @param markdown_input_path A length-one character string with a path to a
#'   Markdown file. Provide either `markdown_input_path` or `markdown_text`, but
#'   not both. Leave both as `NULL` only when using the RStudio addin mode.
#' @param markdown_text A character vector containing Markdown source. Multiple
#'   elements are joined with newline characters. Provide either
#'   `markdown_text` or `markdown_input_path`, but not both. Leave both as
#'   `NULL` only when using the RStudio addin mode.
#' @param html_output_file Logical scalar. If `TRUE`, the HTML is also written
#'   to `html_output_path`.
#' @param html_output_path Length-one character string with the file path where
#'   the HTML document should be written. If this is `NULL` and
#'   `markdown_input_path` is provided, the default is
#'   `paste0(markdown_input_path, ".html")`. In RStudio addin mode, the same
#'   default is computed from the active Markdown file path. When
#'   `markdown_text` is used and `html_output_file = TRUE`, `html_output_path`
#'   must be supplied.
#' @param open_html Logical scalar. If `TRUE` and `html_output_file = TRUE`, the
#'   written HTML file is opened with the system default browser.
#'
#' @return A length-one UTF-8 character string containing a complete HTML
#'   document. If a file is written, the returned string has an
#'   `html_output_path` attribute with the normalized output path. In RStudio
#'   addin mode, invalid active-document selections return `NULL` invisibly
#'   after showing a message.
#' @export
#'
#' @examples
#' html <- gitHubFlavouredMarkdownToHtml(
#'   markdown_text = c(
#'     "# Demo",
#'     "",
#'     "> [!NOTE]",
#'     "> GitHub-style alerts are supported.",
#'     "",
#'     "- [x] task lists",
#'     "- [ ] unchecked items",
#'     "",
#'     "| a | b |",
#'     "| :- | -: |",
#'     "| 1 | 2 |",
#'     "",
#'     "```mermaid",
#'     "graph TD",
#'     "  A --> B",
#'     "```"
#'   ),
#'   html_output_file = FALSE
#' )
gitHubFlavouredMarkdownToHtml <- function(markdown_input_path = NULL,
                                          markdown_text = NULL,
                                          html_output_file = TRUE,
                                          html_output_path = NULL,
                                          open_html = TRUE) {
  use_active_rstudio_file <- is.null(markdown_input_path) && is.null(markdown_text)

  stopifnot(
    "markdown_input_path must be NULL or a non-empty length-one character string" =
      is.null(markdown_input_path) ||
        (is.character(markdown_input_path) && length(markdown_input_path) == 1L &&
           !is.na(markdown_input_path) && nzchar(markdown_input_path)),
    "markdown_text must be NULL or a character vector with no missing values" =
      is.null(markdown_text) ||
        (is.character(markdown_text) && length(markdown_text) >= 1L && !anyNA(markdown_text)),
    "provide at most one of markdown_input_path or markdown_text" =
      !(is.null(markdown_input_path) == FALSE && is.null(markdown_text) == FALSE),
    "html_output_file must be a non-missing logical scalar" =
      is.logical(html_output_file) && length(html_output_file) == 1L && !is.na(html_output_file),
    "open_html must be a non-missing logical scalar" =
      is.logical(open_html) && length(open_html) == 1L && !is.na(open_html),
    "html_output_path must be NULL or a non-empty length-one character string" =
      is.null(html_output_path) ||
        (is.character(html_output_path) && length(html_output_path) == 1L &&
           !is.na(html_output_path) && nzchar(html_output_path))
  )

  active_document <- NULL
  if (isTRUE(use_active_rstudio_file)) {
    active_document <- ghmd2html_active_rstudio_markdown_document()
    if (is.null(active_document)) return(invisible(NULL))
    markdown_input_path <- active_document$path
  }

  if (!is.null(active_document)) {
    markdown <- paste(active_document$contents, collapse = "\n")
  } else if (!is.null(markdown_input_path)) {
    stopifnot(
      "markdown_input_path must point to an existing file" = file.exists(markdown_input_path),
      "markdown_input_path must not point to a directory" = !dir.exists(markdown_input_path)
    )
    markdown <- paste(readLines(markdown_input_path, warn = FALSE, encoding = "UTF-8"), collapse = "\n")
  } else {
    markdown <- paste(markdown_text, collapse = "\n")
  }

  if (isTRUE(html_output_file) && is.null(html_output_path)) {
    stopifnot(
      "html_output_path is required when markdown_text is used with html_output_file = TRUE" =
        !is.null(markdown_input_path)
    )
    html_output_path <- paste0(markdown_input_path, ".html")
  }

  html <- .Call(C_ghmd2html_convert, enc2utf8(markdown))

  if (isTRUE(html_output_file)) {
    output_dir <- dirname(html_output_path)
    stopifnot(
      "html_output_path directory must exist" = dir.exists(output_dir)
    )
    writeLines(html, con = html_output_path, useBytes = TRUE)
    normalized_output_path <- normalizePath(html_output_path, winslash = "/", mustWork = TRUE)
    attr(html, "html_output_path") <- normalized_output_path
    if (isTRUE(open_html)) utils::browseURL(normalized_output_path)
  }

  html
}

# Internal helper used by the RStudio addin registration in inst/rstudio/addins.dcf.
# It is deliberately not exported so the package remains a one-function API.
ghmd2html_active_rstudio_markdown_document <- function() {
  cannot_use_prefix <- "ghmd2html cannot be used on the active RStudio document"

  if (!requireNamespace("rstudioapi", quietly = TRUE)) {
    ghmd2html_message(
      paste0(cannot_use_prefix, ": the rstudioapi package is not installed.")
    )
    return(NULL)
  }

  if (!isTRUE(rstudioapi::isAvailable())) {
    ghmd2html_message(
      paste0(cannot_use_prefix, ": there is no active RStudio API session.")
    )
    return(NULL)
  }

  context <- tryCatch(
    rstudioapi::getActiveDocumentContext(),
    error = function(err) {
      ghmd2html_message(
        paste0(cannot_use_prefix, ": the active document could not be read. ", conditionMessage(err))
      )
      NULL
    }
  )
  if (is.null(context)) return(NULL)

  path <- context$path
  if (!is.character(path) || length(path) != 1L || is.na(path) || !nzchar(path)) {
    ghmd2html_message(
      paste0(cannot_use_prefix, ": the active file is not a saved Markdown file.")
    )
    return(NULL)
  }

  path <- normalizePath(path, winslash = "/", mustWork = FALSE)
  if (!ghmd2html_is_markdown_path(path)) {
    ghmd2html_message(
      paste0(cannot_use_prefix, ": the current active file is not Markdown. Supported extensions are .md, .markdown, .mdown, .mkd, and .gfm.")
    )
    return(NULL)
  }

  if (!file.exists(path) || dir.exists(path)) {
    ghmd2html_message(
      paste0(cannot_use_prefix, ": save the active Markdown file to disk first.")
    )
    return(NULL)
  }

  contents <- context$contents
  if (is.null(contents)) {
    contents <- readLines(path, warn = FALSE, encoding = "UTF-8")
  }
  contents <- as.character(contents)
  contents[is.na(contents)] <- ""

  list(path = path, contents = contents)
}

ghmd2html_is_markdown_path <- function(path) {
  grepl("[.](md|markdown|mdown|mkd|gfm)$", path, ignore.case = TRUE)
}

ghmd2html_message <- function(text) {
  did_dialog <- FALSE
  if (requireNamespace("rstudioapi", quietly = TRUE) && isTRUE(rstudioapi::isAvailable())) {
    did_dialog <- isTRUE(tryCatch({
      rstudioapi::showDialog("ghmd2html", text)
      TRUE
    }, error = function(...) FALSE))
  }
  if (!did_dialog) message(text)
  invisible(NULL)
}
