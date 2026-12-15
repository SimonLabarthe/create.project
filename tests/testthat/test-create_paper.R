test_that("placeholders are filled and special characters escaped", {
  dir <- withr::local_tempdir()
  # HERE: format = "latex" added, because the default is quarto now (same in the next 3 tests)
  create_paper(dir, title = "X & Y: 50% of the story", email = "a@b.c", format = "latex")
  tex <- readLines(file.path(dir, "main.tex"))

  expect_false(any(grepl("\\{\\{[a-z_]+\\}\\}", tex)))
  expect_true(any(grepl("X \\& Y: 50\\% of the story", tex, fixed = TRUE)))
  expect_true(any(grepl("\\textbf{X", tex, fixed = TRUE)))
  expect_true(file.exists(file.path(dir, "references.bib")))
})

test_that("an existing main.tex is never overwritten", {
  dir <- withr::local_tempdir()
  writeLines("my draft", file.path(dir, "main.tex"))
  create_paper(dir, format = "latex")
  expect_equal(readLines(file.path(dir, "main.tex")), "my draft")
})

test_that("software papers get their own body and the package name", {
  dir <- withr::local_tempdir()
  create_paper(dir, "software", package = "coolfun",
               repo_url = "https://github.com/me/coolfun", format = "latex")
  tex <- paste(readLines(file.path(dir, "main.tex")), collapse = "\n")

  expect_match(tex, "Statement of Need", fixed = TRUE)
  expect_false(grepl("Theoretical Framework", tex, fixed = TRUE))
  expect_match(tex, "remotes::install_github(\"me/coolfun\")", fixed = TRUE)
  expect_match(tex, "\\usepackage{listings}", fixed = TRUE)
})

test_that("example figures land in the figures folder", {
  dir <- withr::local_tempdir()
  create_paper(file.path(dir, "5_docs"), figures_dir = "../4_outputs/figures/", format = "latex")
  expect_true(file.exists(file.path(dir, "4_outputs", "figures", "example_duel.pdf")))
})

test_that("quarto papers get main.qmd, the LaTeX header and the reference style", {
  dir <- withr::local_tempdir()
  create_paper(dir, title = "X & Y: 50% of *the* story", format = "quarto")
  qmd <- readLines(file.path(dir, "main.qmd"))

  expect_false(any(grepl("\\{\\{[a-z_]+\\}\\}", qmd)))
  expect_true(any(grepl("{{< pagebreak >}}", qmd, fixed = TRUE)))
  # HERE: no ** around the title any more: your research.qmd template no longer makes it bold
  expect_true("title: 'X & Y: 50% of \\*the\\* story'" %in% qmd)
  expect_true("csl: main_files/apa.csl" %in% qmd)
  expect_true("date: today" %in% qmd)
  expect_true(any(grepl("{{< words-body >}}", qmd, fixed = TRUE)))
  expect_true(all(file.exists(file.path(dir, c("references.bib", file.path("main_files", c("header.tex", "apa.csl", "reference.docx", "abbreviations.lua", "section-words.lua", "wordcount/wordcount.lua")))))))
  expect_true(any(grepl("^  - main_files/abbreviations.lua", qmd)))
  expect_true(any(grepl("^    path: main_files/section-words.lua", qmd)))
  expect_true("::: {#abbreviations}" %in% qmd)
  # nothing else next to the paper, and the look is in header.tex, not in the YAML
  expect_setequal(list.files(dir), c("main.qmd", "references.bib", "main_files"))
  expect_false(any(grepl("linkcolor|geometry", qmd)))
  expect_false(file.exists(file.path(dir, "main.tex")))
})

test_that("quarto: email and affiliation go in a footnote on the author's name", {
  dir <- withr::local_tempdir()
  create_paper(dir, author = "O'Brien", format = "quarto")
  qmd <- readLines(file.path(dir, "main.qmd"))
  expect_true("author: 'O''Brien'" %in% qmd)
  expect_false(any(grepl("\\thanks{", qmd, fixed = TRUE)))

  dir <- withr::local_tempdir()
  create_paper(dir, "software", email = "a@b.c", affiliation = "Uni", student_id = "123",
               date = "May 2026", format = "quarto")
  qmd <- readLines(file.path(dir, "main.qmd"))
  # HERE: "Your Name" instead of "Simon Labarthe": that is create_paper()'s default author in your local version
  expect_true(paste0("author: 'Your Name`\\thanks{Uni. \\\\\\indent \\href{mailto:a@b.c}{a@b.c}. ",
                     "\\\\\\indent Student no.~123.}`{=latex}'") %in% qmd)
  expect_true("date: 'May 2026'" %in% qmd)
  expect_true(any(grepl("Statement of Need", qmd, fixed = TRUE)))
})

test_that("an existing main.qmd is never overwritten", {
  dir <- withr::local_tempdir()
  writeLines("my draft", file.path(dir, "main.qmd"))
  create_paper(dir, format = "quarto")
  expect_equal(readLines(file.path(dir, "main.qmd")), "my draft")
})

test_that("other reference styles are downloaded from the Zotero repository", {
  dir <- withr::local_tempdir()
  create_paper(dir, bib_style = "chicago-author-date", format = "quarto")
  expect_true("csl: https://www.zotero.org/styles/chicago-author-date" %in% readLines(file.path(dir, "main.qmd")))
  expect_false(file.exists(file.path(dir, "main_files", "apa.csl")))
})

# HERE: new test, with no format given you get quarto + apa.csl + the word count
test_that("by default: quarto paper with apa.csl and the word count extension", {
  dir <- withr::local_tempdir()
  create_paper(dir)
  qmd <- readLines(file.path(dir, "main.qmd"))
  expect_true("csl: main_files/apa.csl" %in% qmd)
  expect_true(any(grepl("main_files/wordcount/wordcount.lua", qmd, fixed = TRUE)))
  expect_true(file.exists(file.path(dir, "main_files", "apa.csl")))
  expect_false(file.exists(file.path(dir, "main.tex")))
})

# HERE: new test, the subtitle used to stay as a literal {{subtitle}}. the * are escaped (\*) so Markdown prints them instead of making italics
test_that("the subtitle is filled in", {
  dir <- withr::local_tempdir()
  create_paper(dir, subtitle = "A *tiny* test")
  qmd <- readLines(file.path(dir, "main.qmd"))
  expect_true("subtitle: 'A \\*tiny\\* test'" %in% qmd)
})
