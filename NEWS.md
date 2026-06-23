# ghmd2html 0.1.3

- Added RStudio addin registration at `inst/rstudio/addins.dcf`.
- Enabled zero-argument addin mode for `gitHubFlavouredMarkdownToHtml()` when called from RStudio with an active saved Markdown file.
- Addin mode renders the current editor contents, including unsaved edits, and writes to `paste0(active_file_path, ".html")` by default.
- Added clear messages for unsupported active files, unsaved active documents, or missing RStudio API access.
- Updated README, Rd documentation, tests, and GitHub Actions workflow for repository publication.

# ghmd2html 0.1.2

- Fixed splitting of consecutive GitHub alert blocks.
- Preserved visible bullet markers in task-list items.
- Changed ASCII STL shading from blue to grey.
- Added regression tests for alert splitting, task-list bullets, and STL colours.

# ghmd2html 0.1.1

- Added standalone HTML support for GitHub-style alerts, MathJax math, Mermaid, GeoJSON, TopoJSON, and ASCII STL widgets.
- Improved diagram and math post-processing parity with the bundled reference editor.

# ghmd2html 0.1.0

- Initial source package with one exported R function and a self-contained C converter.
