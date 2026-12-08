#' create a reproducible R project
#'
#' * `type = "research"`: numbered data pipeline (`1_raw_data/` ... `6_archives/`),
#'   renv, paper in `5_docs/`.
#' * `type = "package"`: standard R package (`R/`, `man/`, `tests/`, `vignettes/`,
#'   `data-raw/`, `inst/`), paper in `paper/`.
#'
#' both get DESCRIPTION, MIT license, README, ignore files and a first git
#' commit on `main`. every step skips what already exists.
#'
#' each successful call adds 1 to an anonymous public counter shown on the
#' GitHub README (no data is sent, only the hit). turn it off with
#' `options(create.project.count = FALSE)`.
#'
#' @param path           project folder, created if needed; its name becomes the project name
#' @param type           "research" or "package"
#' @param title          paper title
#' @param author,email   used in DESCRIPTION, LICENSE, git and the paper
#' @param github_user    GitHub account, used for the repo URL
#' @param publish_github TRUE creates a private GitHub repo and pushes
#'   (needs a token once: `usethis::create_github_token()`)
#' @param format         the paper: "quarto" (main.qmd, default: APA references
#'   via apa.csl + automatic word count) or "latex" (main.tex), see [create_paper()]
#' @return the project path, invisibly
#' @export
#' @examples
#' \dontrun{
#' create_project("~path", title = "Why does X affect Y?")
#' create_project("~path", type = "package")
#' create_project("~path", format = "latex")
#' }
create_project <- function(path,
                           type           = c("research", "package"),
                           title          = "[Insert Title]",
                           author         = "[Your Name]",
                           email          = "gmail@chucknorris.com",
                           github_user    = "You",
                           publish_github = FALSE,
                           format         = c("quarto", "latex"),
                           ask            = interactive()) {

  if (ask && missing(path)) {
    how <- ask_choice("how do you want to choose the project folder?",
                      c("select with mouse", "type the path"))

    path <- if (how == "type the path") {
      ask_text("project folder (e.g. C:/Users/you/project)")
    } else {
        file.path(ask_folder_dialog(), ask_text("name of the project folder:"))
      }
  }

  if (ask && missing(type)) {
    type <- ask_choice("type of project?", c("research", "package"))
  }
  if (ask && missing(format)) {
    format <- if (ask_yes_no("Quarto paper (APA references + automatic word count)? no = LaTeX")) "quarto" else "latex"
  }
  if (ask && missing(publish_github)) {
    publish_github <- ask_yes_no("create a private GitHub repo and push?", default = FALSE)
  }

  type   <- match.arg(type)
  format <- match.arg(format)
  if (type == "research") set_renv_library_root()

  name     <- basename(fs::path_abs(path))
  pkg      <- gsub("[^A-Za-z0-9.]", ".", name)
  repo_url <- sprintf("https://github.com/%s/%s", github_user, pkg)

  if (!file.exists(file.path(path, "DESCRIPTION"))) {
    usethis::create_package(
      path,
      fields = list(
        Package     = pkg,
        `Authors@R` = utils::as.person(sprintf("%s <%s> [aut, cre]", author, email)),
        URL         = repo_url
      ),
      rstudio = FALSE, check_name = FALSE, open = FALSE
    )
  }
  usethis::local_project(path)

  if (!length(Sys.glob("*.Rproj"))) {
    file.copy(system.file("templates", "project.Rproj", package = "create.project", mustWork = TRUE),
              paste0(name, ".Rproj"))
  }
  usethis::use_build_ignore(c("^.*\\.Rproj$", "^\\.Rproj\\.user$"), escape = FALSE)
  usethis::use_git_ignore(c(".Rproj.user", ".Rhistory", ".RData", ".Renviron", latex_junk))
  usethis::use_mit_license(author)

  if (type == "research") {
    research_layout(author)
    create_paper(dir = "5_docs", type = "research", title = title, author = author, email = email,
                 figures_dir = "../4_outputs/figures/", repo_url = repo_url, format = format)
  } else {
    package_layout()
    create_paper(dir = "paper", type = "software", title = title, author = author, email = email,
                 figures_dir = "figures/", repo_url = repo_url, package = pkg, format = format)
  }
  write_readme(type, name, repo_url, format)

  if (type == "research" && !dir.exists("renv")) {
    renv::init(project = ".", bare = TRUE, restart = FALSE, load = FALSE)
  }

  if (!dir.exists(".git")) {
    gert::git_init(".")
    gert::git_config_set("user.name",  author)
    gert::git_config_set("user.email", email)
    gert::git_add(".")
    gert::git_commit("chore: initial project scaffold")
    if (gert::git_branch() == "master") gert::git_branch_move("master", "main")
  }
  if (publish_github) usethis::use_github(private = TRUE)

  count_use()   # HERE: +1 on the public counter, only reached when the project was created without error
  message("done: open ", name, ".Rproj")
  invisible(path)
}

# HERE: new helper. one GET request to Abacus (free counter, no account): /hit/<namespace>/<key> adds 1 and creates the counter the first time. the README badge reads it with /get/, which does not add anything
# HERE: sends nothing about the user (no path, name or email): the server only sees an anonymous request
# HERE: never blocks or breaks create_project(): 3 s timeout, every error or warning swallowed by try()
# HERE: skipped when options(create.project.count = FALSE) is set (opt-out) and while the tests run, so devtools::test() does not inflate the count
count_use <- function(url = "https://abacus.jasoncameron.dev/hit/simonlabarthe-create-project/projects") {
  if (isFALSE(getOption("create.project.count", TRUE))) return(invisible(FALSE))
  if (identical(Sys.getenv("TESTTHAT"), "true")) return(invisible(FALSE))
  old <- options(timeout = 3)
  on.exit(options(old))
  ok <- try(suppressWarnings(readLines(url, warn = FALSE)), silent = TRUE)
  invisible(!inherits(ok, "try-error"))
}

latex_junk <- c("*.aux", "*.log", "*.out", "*.toc", "*.bbl", "*.bcf", "*.blg",
                "*.run.xml", "*.fls", "*.fdb_latexmk", "*.synctex.gz",
                ".quarto/", "*_files/")

research_layout <- function(author) {
  fs::dir_create(c("1_raw_data", "2_scripts", "3_derived_data",
                   "4_outputs/figures", "4_outputs/tables", "5_docs", "6_archives"))

  scripts <- c(
    "01_extract_raw_data.R"     = "extract raw data into 1_raw_data/",
    "02_clean_and_merge_data.R" = "clean and merge into 3_derived_data/",
    "03_descriptive_analysis.R" = "descriptive tables into 4_outputs/tables/",
    "04_regression_analysis.R"  = "estimation",
    "05_figures_and_tables.R"   = "figures and tables for the paper"
  )
  for (nm in names(scripts)) {
    write_if_missing(file.path("2_scripts", nm),
                     c(paste("#", scripts[[nm]]), paste("# author:", author),
                       paste("# created:", Sys.Date()), ""))
  }

  usethis::use_git_ignore(c("1_raw_data/", "3_derived_data/", "4_outputs/", "*.pdf"))
  usethis::use_build_ignore(c("1_raw_data", "2_scripts", "3_derived_data",
                              "4_outputs", "5_docs", "6_archives"))
}

package_layout <- function() {
  usethis::use_testthat()
  usethis::use_vignette("introduction")
  usethis::use_data_raw("DATASET", open = FALSE)

  write_if_missing("R/hello.R", c(
    "#' say hello (example: replace with your own functions)",
    "#'",
    "#' @param name who to greet",
    "#' @return the greeting",
    "#' @export",
    "hello <- function(name = \"world\") paste0(\"hello, \", name, \"!\")"
  ))
  write_if_missing("tests/testthat/test-hello.R", c(
    "test_that(\"hello greets by name\", {",
    "  expect_equal(hello(\"you\"), \"hello, you!\")",
    "})"
  ))

  fs::dir_create("inst")
  write_if_missing("inst/CITATION", "citation(auto = meta)")

  usethis::use_build_ignore("paper")
  usethis::use_git_ignore("paper/*.pdf")
}

write_readme <- function(type, name, repo_url, format) {
  body <- if (type == "research") {
    c("## reproduce", "",
      "1. `renv::restore()`",
      "2. run the scripts in `2_scripts/` in numeric order",
      if (format == "quarto") "3. render `5_docs/main.qmd`" else "3. compile `5_docs/main.tex` (with biber)")
  } else {
    c("## install", "",
      "```r",
      sprintf("remotes::install_github(\"%s\")", sub("^https://github.com/", "", repo_url)),
      "```")
  }
  write_if_missing("README.md", c(paste("#", name), "", "[One line: what this is.]", "", body))
}

ask_yes_no <- function(question, default = TRUE) {
  hint   <- if (default) "[Y/n]" else "[y/N]"
  answer <- tolower(trimws(readline(paste(question, hint, ""))))
  if (answer == "") return(default)
  answer %in% c("y", "yes", "o", "oui")
}

ask_choice <- function(question, choices) {
  pick <- utils::menu(choices, title = question)
  if (pick == 0) stop("cancelled", call. = FALSE)
  choices[pick]
}

ask_text <- function(question) {
  answer <- trimws(gsub("^[\"']|[\"']$", "", trimws(readline(paste(question, "")))))
  if (answer == "") stop("no folder given", call. = FALSE)
  chartr("\\", "/", answer)
}

ask_folder_dialog <- function(caption = "where should the project folder go?") {
  dir <- if (requireNamespace("rstudioapi", quietly = TRUE) && rstudioapi::isAvailable()) {
    rstudioapi::selectDirectory(caption = caption)
  } else {
    tcltk::tk_choose.dir(caption = caption)
  }

  if (is.null(dir) || is.na(dir) || dir =="") stop ("cancelled", call. = TRUE)
  chartr("\\", "/", dir)

}

set_renv_library_root <- function(renviron = path.expand("~/.Renviron")) {
  if (nzchar(Sys.getenv("RENV_PATHS_LIBRARY_ROOT"))) return(invisible())

  root <- if (.Platform$OS.type == "windows") {
    chartr("\\", "/", file.path(Sys.getenv("LOCALAPPDATA"), "renv", "library"))
  } else {
    path.expand("~/.local/share/renv/library")
  }

  cat(sprintf("RENV_PATHS_LIBRARY_ROOT=%s\n", root),
      file = renviron, append = TRUE)

  Sys.setenv(RENV_PATHS_LIBRARY_ROOT = root)
  message("once per computer: RENV_PATHS_LIBRARY_ROOT=", root, " added to ", renviron)
  invisible(root)
}

write_if_missing <- function(path, lines) {
  if (!file.exists(path)) writeLines(lines, path)
}
