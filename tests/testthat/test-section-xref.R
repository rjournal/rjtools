# Section cross-references (#145): PDF tests first, HTML tests below.
# The article in tests/section-xref has one section, one subsection labelled
# `sec-1`, and one reference to it: "See Section \@ref(sec-1)."

test_that("PDF section references match the printed section numbers", {
  skip_on_cran()
  skip_if_not(rmarkdown::pandoc_available("2.0"), "pandoc is not available")
  skip_if_not(nzchar(Sys.which("pdflatex")), "pdflatex is not available")

  # Render in a temporary folder, so that no RJournal.sty is there already
  # and the one shipped with the package is used.
  dir <- tempfile("section-xref")
  dir.create(dir)
  on.exit(unlink(dir, recursive = TRUE), add = TRUE)
  file.copy(test_path("..", "section-xref", "t.Rmd"), dir)

  # rjournal_pdf_article() first lets bookdown try to compile the article
  # without its wrapper, which always fails. After a failed compile, tinytex
  # runs `tlmgr update --all --self`, which takes 20 seconds or more.
  # Switching automatic installation off makes that attempt fail at once.
  old_opts <- options(tinytex.install_packages = FALSE)
  on.exit(options(old_opts), add = TRUE)

  # clean = FALSE keeps RJwrapper.aux, where LaTeX records the labels
  suppressWarnings(suppressMessages(
    rmarkdown::render(
      file.path(dir, "t.Rmd"),
      output_format = rjournal_pdf_article(),
      clean = FALSE, quiet = TRUE
    )
  ))
  expect_true(file.exists(file.path(dir, "t.pdf")))

  # What \label records: the first item of each \newlabel line is the number
  # that \ref prints. It must not include the hidden chapter (article) number.
  aux <- xfun::read_utf8(file.path(dir, "RJwrapper.aux"))
  expect_true(any(grepl("\\newlabel{intro}{{1}", aux, fixed = TRUE)))
  expect_true(any(grepl("\\newlabel{sec-1}{{1.1}", aux, fixed = TRUE)))

  # What the reader sees: the heading and the reference show the same number.
  skip_if_not_installed("pdftools")
  txt <- paste(pdftools::pdf_text(file.path(dir, "t.pdf")), collapse = "\n")
  expect_match(txt, "1\\s+Introduction")
  expect_match(txt, "1\\.1\\s+Existing software")
  expect_match(txt, "See Section 1\\.1\\.")
  expect_no_match(txt, "2\\.1\\.1", fixed = FALSE)
})

# Section cross-references in the HTML (#145).

test_that("the Lua filter turns section references into numbered links", {
  skip_on_cran()
  skip_if_not(rmarkdown::pandoc_available("2.17"), "pandoc is not available")

  # Run pandoc with the filter alone: no knitr, no distill, no bookdown.
  dir <- tempfile("section-xref-lua")
  dir.create(dir)
  on.exit(unlink(dir, recursive = TRUE), add = TRUE)
  md <- file.path(dir, "in.md")
  xfun::write_utf8(c(
    "# Introduction {#intro}",
    "",
    "See Section \\@ref(intro), Section \\@ref(sec-1),",
    "Figure \\@ref(fig:plot) and Section \\@ref(nothere).",
    "",
    "## Existing software {#sec-1}",
    "",
    "Some text.",
    "",
    "### Details {#det}",
    "",
    "See \\@ref(det)."
  ), md)
  out <- file.path(dir, "out.html")
  rmarkdown::pandoc_convert(
    md, to = "html5", from = "markdown", output = out,
    options = c(
      "--number-sections", "--wrap", "preserve",
      "--lua-filter", system.file("sec-depth.lua", package = "rjtools")
    )
  )
  html <- paste(xfun::read_utf8(out), collapse = "\n")

  # References to numbered sections (levels 1 and 2) become links.
  expect_match(html, 'Section <a href="#intro">1</a>', fixed = TRUE)
  expect_match(html, 'Section <a href="#sec-1">1.1</a>', fixed = TRUE)

  # Everything else is left as text for bookdown: figures, unknown labels,
  # and headings below level 2, which are not numbered.
  expect_match(html, "Figure @ref(fig:plot)", fixed = TRUE)
  expect_match(html, "Section @ref(nothere)", fixed = TRUE)
  expect_match(html, "See @ref(det)", fixed = TRUE)
})

test_that("HTML section references show the section number", {
  skip_on_cran()
  skip_if_not(rmarkdown::pandoc_available("2.17"), "pandoc is not available")
  # rjournal_web_article() looks up CRAN task views
  skip_if_not_installed("curl")
  skip_if_offline("cran.r-project.org")

  dir <- tempfile("section-xref-html")
  dir.create(dir)
  on.exit(unlink(dir, recursive = TRUE), add = TRUE)
  file.copy(test_path("..", "section-xref", "t.Rmd"), dir)

  # A section label that bookdown cannot find gives the warning
  # "The label(s) ... not found" and "??" in the page.
  expect_no_warning(suppressMessages(
    rmarkdown::render(
      file.path(dir, "t.Rmd"),
      output_format = rjournal_web_article(self_contained = FALSE),
      quiet = TRUE
    )
  ))

  html <- paste(xfun::read_utf8(file.path(dir, "t.html")), collapse = "\n")
  expect_match(html, 'See Section <a href="#sec-1">1.1</a>.', fixed = TRUE)
  expect_no_match(html, "<strong>??</strong>", fixed = TRUE)
  expect_no_match(html, "@ref(sec-1)", fixed = TRUE)
})
