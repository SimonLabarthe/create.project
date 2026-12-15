tools <- new.env()
sys.source(system.file("templates", "project_tools.R", package = "create.project"), envir = tools)

scaffold <- function(type = "research", env = parent.frame(), ...) {
  path <- file.path(withr::local_tempdir(.local_envir = env), "my_project")
  withr::local_envvar(RENV_PATHS_LIBRARY_ROOT = withr::local_tempdir(.local_envir = env), .local_envir = env)
  suppressMessages(create_project(path, type, ask = FALSE, ...))
  path
}
readme <- function(path) readLines(file.path(path, "README.md"), encoding = "UTF-8")
clean  <- function(path) suppressMessages(tools$clean_project(path))
update <- function(path) suppressMessages(tools$update_readme(path))

test_that("a new project has a README with an empty abstract, no progress and the structure", {
  for (type in c("research", "package")) {
    x <- readme(scaffold(type))
    expect_true("_(empty)_" %in% x)                 # the [guidance] of the template is not an abstract
    expect_true("_(nothing yet)_" %in% x)
    expect_true(any(grepl("main.qmd$", x)))
  }
})

test_that("the README shows the abstract, the modified files, and keeps what you wrote", {
  path  <- scaffold()
  paper <- file.path(path, "5_docs", "main.qmd")
  qmd   <- readLines(paper)
  i <- grep("[1-2 sentences: Empirical", qmd, fixed = TRUE)
  qmd[i] <- "  Fear leads to **anger**. It costs 5% of GDP: a lot."
  writeLines(qmd, paper)
  writeLines("x", file.path(path, "2_scripts", "06_new one.R"))
  writeLines("x", file.path(path, "1_raw_data", "data.csv"))
  cat("my own line\n", file = file.path(path, "README.md"), append = TRUE)
  update(path)
  x <- readme(path)
  expect_true("Fear leads to **anger**. It costs 5% of GDP: a lot." %in% x)
  expect_true(paste0("- ", Sys.Date(), ": modification in 5_docs/main.qmd") %in% x)
  expect_true(paste0("- ", Sys.Date(), ": new file 2_scripts/06_new one.R") %in% x)
  expect_false(any(grepl("^- .*(data.csv|README|03_desc)", x)))
  expect_true("my own line" %in% x)
  update(path)
  expect_equal(readme(path), x)

  # once committed, the date is the date of the commit
  gert::git_add(".", repo = path)
  gert::git_commit("work", repo = path, author = "a <a@b.c> 1750000000 +0000", committer = "a <a@b.c> 1750000000 +0000")
  update(path)
  expect_true("- 2025-06-15: modification in 5_docs/main.qmd" %in% readme(path))
})

test_that("the abstract of a LaTeX paper is found too", {
  path <- scaffold(format = "latex")
  expect_length(tools$paper_abstract(path), 0)
  writeLines(c("\\begin{abstract}", "It is 5\\% larger. % note", "\\end{abstract}"), file.path(path, "5_docs", "main.tex"))
  expect_equal(tools$paper_abstract(path), "It is 5\\% larger.")
})

test_that("a README without markers is left alone", {
  path <- scaffold()
  writeLines("my notes", file.path(path, "README.md"))
  update(path)
  expect_equal(readme(path), "my notes")
})

test_that("clean_project() deletes only the unused default folders", {
  path <- scaffold()
  writeLines("x", file.path(path, "3_derived_data", "data.csv"))
  expect_setequal(clean(path), c("1_raw_data", "4_outputs/tables", "6_archives"))
  expect_true(file.exists(file.path(path, "3_derived_data", "data.csv")))
  # the paper still shows the example figures
  expect_true(file.exists(file.path(path, "4_outputs", "figures", "example_duel.pdf")))
  expect_true(all(dir.exists(file.path(path, c("2_scripts", "5_docs", "R")))))

  # paper without them: they go, and 4_outputs with them
  writeLines("my paper", file.path(path, "5_docs", "main.qmd"))
  expect_setequal(clean(path), c("4_outputs/figures", "4_outputs"))
})

test_that("clean_project() never deletes a file of yours", {
  path <- scaffold()
  writeLines("my paper", file.path(path, "5_docs", "main.qmd"))
  mine <- file.path(path, c("1_raw_data/sub/a.csv", "4_outputs/figures/mine.pdf", "6_archives/.hidden"))
  dir.create(dirname(mine[1]))
  for (f in mine) writeLines("x", f)
  clean(path)
  expect_true(all(file.exists(mine)))
})
