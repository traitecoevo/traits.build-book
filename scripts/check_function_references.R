# Checks that every function the book names exists.
#
# Most of the book's code is shown but not run (`eval = FALSE`), and prose
# names functions in backticks, so rendering the book does not notice a
# function that has been renamed, removed or misspelt. This script reads every
# chapter and stops with a list of the function names it cannot find.
#
# A name is found if it is:
#   * written `pkg::name` or `pkg:::name`, and `pkg` has it (exported, for `::`)
#   * defined in the book itself: `name <- function` in a chapter or in data/*.R
#   * exported by base R, by a package DESCRIPTION lists under Depends or
#     Suggests, or by a package some chapter attaches with `library()`
#   * listed in scripts/function_references_allowed.txt, with the reason
#
# A package that is not installed where the book is rendered cannot be checked.
# Naming one, in `pkg::name()` or `library(pkg)`, is an error unless the allowed
# file lists it as `pkg::*`, which leaves every `pkg::name()` unchecked.
#
# Run from the repository root: Rscript scripts/check_function_references.R

chapters <- c("index.qmd", list.files("content", pattern = "\\.qmd$", full.names = TRUE))
allowed_file <- "scripts/function_references_allowed.txt"

## Pull the R code out of a chapter: its R chunks, and its inline code spans
read_chapter <- function(path) {
  lines <- readLines(path, warn = FALSE)
  # A block opened with n backticks is closed by a line of n or more and
  # nothing else, so a longer fence can hold shorter ones as text
  ticks <- attr(regexpr("^\\s*`{3,}", lines), "match.length") - nchar(sub("^(\\s*).*", "\\1", lines))
  bare <- grepl("^\\s*`{3,}\\s*$", lines)
  in_block <- logical(length(lines))
  is_r <- logical(length(lines))
  open_ticks <- 0
  open_is_r <- FALSE
  for (i in seq_along(lines)) {
    if (open_ticks == 0) {
      if (ticks[i] >= 3) {
        open_ticks <- ticks[i]
        open_is_r <- grepl("^\\s*`+\\s*\\{?r\\b", lines[i])
        in_block[i] <- TRUE
      }
    } else {
      in_block[i] <- TRUE
      if (bare[i] && ticks[i] >= open_ticks) open_ticks <- 0 else is_r[i] <- open_is_r
    }
  }

  prose <- lines
  prose[in_block] <- ""
  spans <- regmatches(prose, gregexpr("`[^`]+`", prose))

  list(
    chunk = data.frame(line = which(is_r), text = lines[is_r]),
    inline = data.frame(
      line = rep(seq_along(spans), lengths(spans)),
      text = gsub("^`r? ?|`$", "", unlist(spans))
    )
  )
}

## Function calls in a piece of code: `name(`, with its package if it has one.
## The same pattern picks up definitions, which is how book functions are found.
call_pattern <- "(?<![A-Za-z0-9._$@])(?:([A-Za-z][A-Za-z0-9.]*)(:::?))?([A-Za-z.][A-Za-z0-9._]*)\\("
calls_in <- function(code, path) {
  if (nrow(code) == 0) return(NULL)
  # comments and strings can name anything
  text <- gsub("\"[^\"]*\"|'[^']*'", "\"\"", code$text)
  text <- sub("#.*$", "", text)
  m <- gregexpr(call_pattern, text, perl = TRUE)
  found <- regmatches(text, m)
  n <- lengths(found)
  if (sum(n) == 0) return(NULL)
  parts <- regmatches(unlist(found), regexec(call_pattern, unlist(found), perl = TRUE))
  data.frame(
    file = path,
    line = rep(code$line, n),
    package = vapply(parts, `[`, "", 2),
    colons = vapply(parts, `[`, "", 3),
    name = vapply(parts, `[`, "", 4)
  )
}

definitions_in <- function(text) {
  m <- regmatches(text, regexec("^\\s*`?([A-Za-z.][A-Za-z0-9._]*)`?\\s*(<-|=)\\s*function\\s*\\(", text))
  unlist(lapply(m, `[`, 2))
}

parsed <- lapply(chapters, read_chapter)
names(parsed) <- chapters

calls <- do.call(rbind, lapply(chapters, function(p) {
  rbind(calls_in(parsed[[p]]$chunk, p), calls_in(parsed[[p]]$inline, p))
}))

chunk_text <- unlist(lapply(parsed, function(x) x$chunk$text))
helper_files <- list.files("data", pattern = "\\.R$", full.names = TRUE)
defined <- unique(stats::na.omit(c(
  definitions_in(chunk_text),
  definitions_in(unlist(lapply(helper_files, readLines, warn = FALSE)))
)))

## Packages whose functions the book can call without naming the package
description <- read.dcf("DESCRIPTION", fields = c("Depends", "Suggests"))
declared <- unlist(strsplit(description[!is.na(description)], ","))
declared <- setdiff(trimws(sub("\\(.*\\)", "", declared)), c("R", ""))
attached <- unlist(regmatches(
  chunk_text, gregexpr("(?<=library\\()[A-Za-z][A-Za-z0-9.]*(?=\\))", chunk_text, perl = TRUE)
))
base_packages <- c("base", "stats", "utils", "methods", "graphics", "grDevices", "datasets", "tools")

allowed <- if (file.exists(allowed_file)) readLines(allowed_file, warn = FALSE) else character()
allowed <- trimws(sub("#.*$", "", allowed))
allowed <- allowed[nzchar(allowed)]
# `pkg::*` entries: packages whose functions are not checked
unchecked <- sub("::\\*$", "", grep("::\\*$", allowed, value = TRUE))
allowed <- setdiff(allowed, paste0(unchecked, "::*"))

packages <- setdiff(unique(c(base_packages, declared, attached)), unchecked)
missing_packages <- packages[!vapply(packages, requireNamespace, logical(1), quietly = TRUE)]
if (length(missing_packages) > 0) {
  stop(
    "Not installed, so their functions cannot be checked: ", paste(missing_packages, collapse = ", "),
    ". Install them, or list each in ", allowed_file, " as `pkg::*` with the reason."
  )
}
exported <- unique(unlist(lapply(packages, getNamespaceExports)))

## R's own syntax, which looks like a call
syntax <- c("function", "if", "for", "while", "switch", "repeat", "return", "c")

exists_in <- function(package, name, colons) {
  if (!requireNamespace(package, quietly = TRUE)) return(NA)
  if (colons == "::") name %in% getNamespaceExports(package)
  else exists(name, envir = asNamespace(package), inherits = FALSE)
}

qualified <- calls$package != ""
calls$found <- NA
calls$found[qualified] <- mapply(exists_in, calls$package[qualified], calls$name[qualified], calls$colons[qualified])
calls$found[!qualified] <- calls$name[!qualified] %in% c(defined, exported, allowed, syntax)
full_name <- paste0(calls$package, calls$colons, calls$name)
calls$found[full_name %in% allowed | calls$package %in% unchecked] <- TRUE

unknown_package <- calls[qualified & is.na(calls$found), ]
not_found <- calls[!is.na(calls$found) & !calls$found, ]

report <- function(x) {
  x$name <- paste0(x$package, x$colons, x$name)
  x <- unique(x[order(x$name, x$file, x$line), c("name", "file", "line")])
  paste0("  ", format(paste0(x$name, "()")), "  ", x$file, ":", x$line, collapse = "\n")
}

cat(sprintf(
  "Checked %d function references (%d distinct) in %d chapters.\n",
  nrow(calls), length(unique(full_name)), length(chapters)
))

unused <- c(
  setdiff(allowed, c(calls$name, full_name)),
  paste0(setdiff(unchecked, c(calls$package, attached)), "::*")
)
unused <- setdiff(unused, "::*")
if (length(unused) > 0) {
  cat("\nListed in ", allowed_file, " but no longer named in the book; remove them:\n  ",
      paste(unused, collapse = "\n  "), "\n", sep = "")
}

if (nrow(unknown_package) > 0) {
  cat(
    "\nIn a package that is not installed, so they cannot be checked:\n", report(unknown_package), "\n\n",
    "Correct the package's name, install it, or list it in ", allowed_file, " as `pkg::*`\nwith the reason.\n",
    sep = ""
  )
}

if (nrow(not_found) > 0) {
  cat("\nFunctions named in the book that do not exist:\n", report(not_found), "\n\n", sep = "")
  cat(
    "Correct the name, attach its package in a chapter with `library()`, or, for a name\n",
    "that is meant not to exist (an old name being explained, a placeholder), add it to\n",
    allowed_file, " with the reason.\n", sep = ""
  )
}

if (nrow(not_found) > 0 || length(unused) > 0 || nrow(unknown_package) > 0) quit(status = 1)
