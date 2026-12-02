# safe_outputs.R -- copy a chapter's report-ready results into SAFE_outputs/<year>/.
#
# The same file is in both chapters (PS_pipeline/ps_data_products/R/ and
# climate-indicators/R/), so each hands its results over in the same layout,
# at the top of its own folder:
#
#   SAFE_outputs/<year>/             <year>_sandbox/ for a run on synthetic data
#     README.txt                     what is here and when each file was made
#     <chapter>.docx                 the chapter text, as rendered
#     tables/<name>.xlsx             the chapter's tables
#     figures/Figure_<n>.png         every captioned figure in the Word file, in order
#
# These are copies. The originals stay where the run wrote them. A run replaces
# the files it makes and leaves the others, so a run that skips a step keeps that
# step's earlier files. Base R only, plus writexl when CSV tables are gathered
# into a workbook.

#' The captioned figures in a Word file, written as Figure_<number>.png.
#' A picture counts as a figure when the text right after it starts with
#' "Figure <prefix>-<n>:" (the caption Quarto writes). Pictures without one,
#' such as icons, are left out. Returns the paths written.
safe_docx_figures <- function(docx, out_dir) {
  tmp <- tempfile("docx_"); dir.create(tmp); on.exit(unlink(tmp, recursive = TRUE))
  utils::unzip(docx, exdir = tmp)
  read_all <- function(f) paste(readLines(f, warn = FALSE, encoding = "UTF-8"), collapse = "\n")
  doc  <- read_all(file.path(tmp, "word", "document.xml"))
  rels <- read_all(file.path(tmp, "word", "_rels", "document.xml.rels"))
  rel  <- regmatches(rels, gregexpr("<Relationship [^>]*>", rels))[[1]]
  attr_of <- function(x, a) sub(paste0('.*[[:space:]]', a, '="([^"]*)".*'), "\\1", x)
  target <- setNames(attr_of(rel, "Target"), attr_of(rel, "Id"))
  pos <- gregexpr('r:embed="rId[0-9]+"', doc)[[1]]
  if (pos[1] < 0) return(character())
  ids <- sub('r:embed="(rId[0-9]+)"', "\\1", regmatches(doc, list(pos))[[1]])
  ends <- c(pos[-1], nchar(doc))
  dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
  written <- character()
  for (k in seq_along(ids)) {
    after <- substr(doc, pos[k], min(ends[k], pos[k] + 20000))
    after <- sub("^[^>]*>", "", after)                       # the rest of the picture's own tag
    txt <- gsub("\u00a0", " ", gsub("<[^>]+>", " ", after), fixed = TRUE)   # Quarto puts a no-break space after the dash
    txt <- trimws(gsub("[[:space:]]+", " ", txt))
    m <- regmatches(txt, regexec("^Figure ?([0-9][0-9.]*)- ?([0-9]+) ?:", txt))[[1]]
    if (!length(m) || is.na(target[ids[k]])) next
    src <- file.path(tmp, "word", target[[ids[k]]])
    if (!file.exists(src)) next
    ext <- tolower(tools::file_ext(src))
    out <- file.path(out_dir, sprintf("Figure_%s-%02d.%s", m[2], as.integer(m[3]), ext))
    file.copy(src, out, overwrite = TRUE)
    written <- c(written, out)
  }
  written
}

#' Copy one run's results into <root>/SAFE_outputs/<year>/.
#'
#' @param root      the chapter's top folder
#' @param year      the report year
#' @param chapter   the chapter's name, for README.txt
#' @param docx      the chapter rendered to Word this run, or NULL; its figures are
#'                  taken from it, replacing figures/
#' @param xlsx      Excel tables made this run, copied into tables/
#' @param csv_book  NULL, or list(file = "<name>.xlsx", csv = <paths>): CSV tables made
#'                  this run, gathered into one workbook in tables/, one sheet per file
#' @param synthetic TRUE when the results come from synthetic test data: the folder is
#'                  <year>_sandbox, so a test run never overwrites a real year's files
#' @param made_by   the script that ran, for README.txt
#' @param note      more lines for README.txt
#' @return list(dir, written): the folder and the files written this run
safe_collect <- function(root, year, chapter, docx = NULL, xlsx = character(), csv_book = NULL,
                         synthetic = FALSE, made_by = "", note = character()) {
  dir <- file.path(root, "SAFE_outputs", paste0(year, if (isTRUE(synthetic)) "_sandbox"))
  dir.create(dir, recursive = TRUE, showWarnings = FALSE)
  written <- character()
  copy_in <- function(src, sub = "") {
    to <- if (nzchar(sub)) file.path(dir, sub) else dir
    dir.create(to, recursive = TRUE, showWarnings = FALSE)
    out <- file.path(to, basename(src))
    if (file.copy(src, out, overwrite = TRUE, copy.date = TRUE)) written <<- c(written, out)
  }
  if (length(docx) == 1 && file.exists(docx)) {
    copy_in(docx)
    unlink(file.path(dir, "figures"), recursive = TRUE)   # numbering can change between renders
    written <- c(written, safe_docx_figures(docx, file.path(dir, "figures")))
  }
  for (f in xlsx[file.exists(xlsx)]) copy_in(f, "tables")
  if (!is.null(csv_book)) {
    csv <- csv_book$csv[file.exists(csv_book$csv)]
    if (length(csv)) {
      if (!requireNamespace("writexl", quietly = TRUE))
        stop("The R package writexl is needed to write ", csv_book$file, call. = FALSE)
      sheets <- lapply(csv, utils::read.csv, check.names = FALSE, stringsAsFactors = FALSE)
      names(sheets) <- substr(sub(paste0("_", year, "$"), "", tools::file_path_sans_ext(basename(csv))), 1, 31)
      dir.create(file.path(dir, "tables"), showWarnings = FALSE)
      out <- file.path(dir, "tables", csv_book$file)
      writexl::write_xlsx(sheets, out)
      written <- c(written, out)
    }
  }

  # README.txt describes the folder as it now is, earlier runs' files included
  files <- setdiff(list.files(dir, recursive = TRUE), "README.txt")
  info  <- file.info(file.path(dir, files))
  writeLines(c(
    paste0(chapter, ": results for the ", year, " SAFE report"),
    paste0("Updated ", format(Sys.time(), "%Y-%m-%d %H:%M"), if (nzchar(made_by)) paste0(" by ", made_by), "."),
    if (isTRUE(synthetic)) c("",
      "SYNTHETIC TEST DATA. These files were made from the synthetic sandbox: every observer",
      "value in them is made up. They are not results and must not go into the report."),
    "",
    "These are copies, made at the end of each run: the chapter text as Word, its tables as",
    "Excel, and its figures as PNG, taken in order from the Word file and named by their",
    "figure numbers. The originals stay where the run wrote them. A run replaces the files",
    "it makes and leaves the others, so a run that skips a step keeps that step's earlier files.",
    note,
    "",
    "Files (date made):",
    sprintf("  %-60s %s", files, format(info$mtime, "%Y-%m-%d %H:%M"))),
    file.path(dir, "README.txt"))
  list(dir = dir, written = written)
}
