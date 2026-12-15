# project tools: update_readme() and clean_project()
# copied here by create.project, uses base R only: the project does not need
# the package create.project to run

# README.md ---------------------------------------------------------------

# rewrites the part of README.md between <!-- AUTO:BEGIN --> and <!-- AUTO:END -->:
# abstract of the paper, last progress, folder structure. the rest is yours
# n: number of lines in "Last progress"
update_readme <- function(root = ".", n = 10) {
  path <- file.path(root, "README.md")
  if (!file.exists(path)) {
    writeLines(c(paste("#", basename(normalizePath(root))), "",
                 "<!-- AUTO:BEGIN -->", "<!-- AUTO:END -->"), path)
  }
  readme <- readLines(path, warn = FALSE, encoding = "UTF-8")
  b <- grep("<!-- AUTO:BEGIN -->", readme, fixed = TRUE)
  e <- grep("<!-- AUTO:END -->",   readme, fixed = TRUE)
  if (length(b) != 1 || length(e) != 1 || e < b) {
    message("README.md not changed: add one line <!-- AUTO:BEGIN --> and, below it, one line <!-- AUTO:END -->")
    return(invisible(FALSE))
  }

  abstract <- paper_abstract(root)
  progress <- last_progress(root, n)
  block <- c("<!-- AUTO:BEGIN -->",
             "<!-- written by update_readme(): do not edit by hand -->", "",
             "## Abstract", "", if (length(abstract)) abstract else "_(empty)_", "",
             "## Last progress", "", if (length(progress)) paste("-", progress) else "_(nothing yet)_", "",
             "## Structure", "", "```", paste0(basename(normalizePath(root)), "/"), folder_tree(root), "```", "",
             "<!-- AUTO:END -->")
  readme <- c(readme[seq_len(b - 1)], block, readme[-seq_len(e)])
  writeLines(enc2utf8(readme), path, useBytes = TRUE)
  message("README.md updated")
  invisible(TRUE)
}

find_paper <- function(root) {
  paper <- file.path(root, c("5_docs", "5_docs", "paper", "paper"), c("main.qmd", "main.tex"))
  paper[file.exists(paper)][1]
}

# abstract of main.qmd or main.tex, as one paragraph. the [guidance] of the template does not count
paper_abstract <- function(root = ".") {
  paper <- find_paper(root)
  if (is.na(paper)) return(character())
  x <- readLines(paper, warn = FALSE, encoding = "UTF-8")
  if (grepl("qmd$", paper)) {
    fences <- grep("^---\\s*$", x)
    if (length(fences) < 2) return(character())
    x <- x[seq(fences[1] + 1, length.out = fences[2] - fences[1] - 1)]
    i <- grep("^abstract:", x)
    if (!length(i)) return(character())
    rest <- x[-seq_len(i[1])]
    stop_at <- c(grep("^\\S", rest), length(rest) + 1)[1]          # next YAML key
    first <- sub("^abstract:\\s*([|>][+-]?)?\\s*", "", x[i[1]])
    x <- c(first, rest[seq_len(stop_at - 1)])
    if (grepl("^[\"'].*[\"']$", first)) x[1] <- substr(first, 2, nchar(first) - 1)
  } else {
    b <- grep("\\begin{abstract}", x, fixed = TRUE)
    e <- grep("\\end{abstract}",   x, fixed = TRUE)
    if (!length(b) || !length(e)) return(character())
    x <- x[seq(b[1] + 1, length.out = max(e[1] - b[1] - 1, 0))]
    x <- sub("(^|[^\\\\])%.*$", "\\1", x)                          # LaTeX comments
  }
  x <- x[!grepl("Keywords", x)]
  x <- paste(x, collapse = "\n")
  x <- gsub("(?s)<!--.*?-->", "", x, perl = TRUE)                  # comments
  x <- gsub("\\{\\{<.*?>\\}\\}", "", x, perl = TRUE)               # {{< pagebreak >}}
  x <- gsub("`[^`]*`\\{=latex\\}", "", x)                          # raw LaTeX
  x <- trimws(strsplit(x, "\n")[[1]])
  x <- x[nzchar(x) & !grepl("^\\\\?\\[.*\\]$", x) & !grepl("^\\\\(noindent|medskip)+$", x)]
  if (length(x)) paste(x, collapse = " ") else character()
}

# "2026-12-15: modification in 5_docs/main.qmd", the n most recent, one line per file.
# date: last commit of the file, or last save when it is not committed yet.
# files ignored by git (data, outputs, PDF) are left out
last_progress <- function(root = ".", n = 10) {
  ignore <- "^(renv/|README\\.md$|\\.|.*/\\.)|\\.Rproj$"
  git <- function(...) {
    out <- suppressWarnings(system2("git", c("-C", shQuote(normalizePath(root)), "-c", "core.quotepath=false", ...),
                                    stdout = TRUE, stderr = FALSE))
    if (!is.null(attr(out, "status"))) return(NULL)
    Encoding(out) <- "UTF-8"
    out
  }
  saved <- function(files) format(file.mtime(file.path(root, files)), "%Y-%m-%d")
  empty <- data.frame(file = character(), date = character(), what = character())

  if (nzchar(Sys.which("git")) && file.exists(file.path(root, ".git"))) {
    log <- git("log", "--no-renames", "--name-status", shQuote("--pretty=format:@%cs %P"))
    if (is.null(log)) return(character())                          # no commit yet
    log  <- log[nzchar(log)]
    head <- grepl("^@", log)
    id   <- cumsum(head)
    date <- substr(log[head], 2, 11)
    root_commit <- !nzchar(trimws(substring(log[head], 12)))       # the first commit: the empty template
    committed <- data.frame(file = sub("^[A-Z]\t", "", log[!head]), date = date[id[!head]],
                            what = ifelse(grepl("^A", log[!head]), "new file", "modification in"),
                            first = root_commit[id[!head]])
    committed <- committed[!duplicated(committed$file), ]          # git log: the most recent commit comes first
    committed <- committed[!committed$first, c("file", "date", "what")]

    status  <- git("status", "--porcelain", "--no-renames", "--untracked-files=all")
    changed <- gsub("^\"|\"$", "", substring(status, 4))
    keep    <- file.exists(file.path(root, changed))
    now <- if (any(keep)) data.frame(file = changed[keep], date = saved(changed[keep]),
                                     what = ifelse(grepl("^(\\?\\?|A)", status[keep]), "new file", "modification in")) else empty
    all <- rbind(now, committed[!committed$file %in% now$file, ])
  } else {
    files <- list.files(root, recursive = TRUE)
    files <- files[!grepl("^(renv|1_raw_data|3_derived_data|4_outputs)/|/main_files/|\\.(pdf|docx)$", files)]
    all <- if (length(files)) data.frame(file = files, date = saved(files), what = "modification in") else empty
  }
  all <- all[!grepl(ignore, all$file) & file.exists(file.path(root, all$file)), ]
  all <- all[order(all$date, decreasing = TRUE), ]
  if (!nrow(all)) return(character())
  utils::head(sprintf("%s: %s %s", all$date, all$what, all$file), n)
}

# folders named in `closed` are shown without their content; at most `max` files per folder
folder_tree <- function(dir, depth = 3, max = 15, closed = c("renv", "main_files", "6_archives"), prefix = "") {
  items <- list.files(dir)
  is_dir <- dir.exists(file.path(dir, items))
  files  <- items[!is_dir]
  show   <- c(items[is_dir], utils::head(files, max))
  if (length(files) > max) show <- c(show, sprintf("... and %d more files", length(files) - max))
  unlist(lapply(seq_along(show), function(i) {
    last <- i == length(show)
    sub  <- file.path(dir, show[i])
    folder <- i <= sum(is_dir)
    c(paste0(prefix, if (last) "└── " else "├── ", show[i], if (folder) "/"),
      if (folder && depth > 1 && !show[i] %in% closed) {
        folder_tree(sub, depth - 1, max, closed, paste0(prefix, if (last) "    " else "│   "))
      })
  }))
}

# cleaning ----------------------------------------------------------------

# run it once, at the very end of the project: deletes the default folders that
# you never used, then updates README.md. a folder with any file of yours in it is kept.
# the example figures of the template do not count as yours, unless the paper still shows them
clean_project <- function(root = ".") {
  figures  <- file.path(root, "4_outputs", "figures")
  examples <- list.files(figures, "^example_(duel|films|height_mass|homeworld|species)\\.(pdf|png)$")
  paper    <- find_paper(root)
  text     <- if (is.na(paper)) "" else paste(readLines(paper, warn = FALSE, encoding = "UTF-8"), collapse = "\n")
  shown    <- vapply(tools::file_path_sans_ext(examples), grepl, logical(1), x = text, fixed = TRUE)
  unlink(file.path(figures, examples[!shown]))

  junk    <- c(".gitkeep", ".DS_Store", "Thumbs.db", "desktop.ini")
  removed <- character()
  for (d in c("1_raw_data", "3_derived_data", "4_outputs/figures", "4_outputs/tables", "4_outputs", "6_archives")) {
    path <- file.path(root, d)
    if (!dir.exists(path)) next
    inside <- list.files(path, recursive = TRUE, all.files = TRUE)
    if (all(basename(inside) %in% junk)) {
      unlink(path, recursive = TRUE)
      removed <- c(removed, d)
    }
  }
  message(if (length(removed)) paste("unused folders deleted:", paste(removed, collapse = ", ")) else "no unused folder")
  update_readme(root)
  invisible(removed)
}
