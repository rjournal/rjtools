# Section cross-references in the PDF (#145).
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
