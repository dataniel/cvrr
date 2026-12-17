# File names R cannot read
#
# On a network drive the names of files may come to R in a form it cannot
# convert: Windows shows and opens them, and R neither lists them as PDF nor
# can ask whether they exist. In a folder of 1,322 internal reports (2026),
# 739 were so, all with Danish letters in the name, though R ran in UTF-8.
# Windows itself reads the names, so the files are copied by Windows, through
# PowerShell, to names in plain letters, and R reads the copies.

#' Copy PDFs to names that R can read
#'
#' Copies the PDFs of a folder to another, with names in plain letters: æ, ø
#' and å become ae, oe and aa, and any other letter that is not plain becomes
#' `_`. The rest of the name is kept, so a CVR number or a year in it still
#' says whose and when. The files themselves are not changed, and the folder
#' they are in is left as it is.
#'
#' For files that Windows shows and opens, but that R does not see or cannot
#' read: [pdf_text()] says so where a folder has any. On a network drive the
#' names may come to R in a form it cannot convert, though R runs in UTF-8.
#' On Windows the copying is done by PowerShell, which reads the names as
#' Windows does; elsewhere by R.
#'
#' @param from The folder with the PDFs. Its subfolders are copied too, into
#'   the one folder `to`.
#' @param to The folder to copy them to. Made if it is not there. Where two
#'   files come to the same name, the second gets a number: `name (2).pdf`.
#'
#' @return A tibble with one row per file copied: `file`, its new name in
#'   `to`, and `original`, the name it had. It is also written beside `to`, as
#'   `<to>_names.csv`, so that the folder holds only PDFs.
#' @seealso [pdf_text()], which reads the copies.
#' @examples
#' \dontrun{
#' n <- pdf_copy_ascii("pdf", "pdf_ascii")
#' t <- pdf_text("pdf_ascii")
#' }
#' @export
pdf_copy_ascii <- function(from, to) {
  if (!is.character(from) || length(from) != 1 || !dir.exists(from))
    cli::cli_abort("{.arg from} must be a folder.")
  if (!is.character(to) || length(to) != 1 || is.na(to))
    cli::cli_abort("{.arg to} must be the path of a folder.")
  from <- normalizePath(from, winslash = "/")
  dir.create(to, showWarnings = FALSE, recursive = TRUE)
  to <- normalizePath(to, winslash = "/")
  if (identical(from, to)) cli::cli_abort("{.arg to} must be another folder than {.arg from}.")
  map <- paste0(sub("/+$", "", to), "_names.csv")
  if (.Platform$OS.type == "windows") .pdf_copy_ascii_windows(from, to, map) else
    .pdf_copy_ascii_r(from, to, map)
  out <- if (file.exists(map)) utils::read.csv(map, fileEncoding = "UTF-8-BOM", stringsAsFactors = FALSE,
                                               colClasses = "character") else
    data.frame(file = character(), original = character())
  names(out) <- c("file", "original")
  cli::cli_inform(c("v" = "{nrow(out)} PDF{?s} copied to {.file {to}}.",
                    "i" = "The old and the new names are in {.file {map}}."))
  tibble::as_tibble(out)
}

# Plain letters for a name: the Danish ones spelled out, the rest a `_`.
.ascii_name <- function(x) {
  x <- enc2utf8(x)
  for (k in seq_along(.ASCII_DANISH)) x <- gsub(names(.ASCII_DANISH)[k], .ASCII_DANISH[[k]], x, fixed = TRUE)
  gsub("[^ -~]", "_", x, perl = TRUE)
}
.ASCII_DANISH <- c("\u00e6" = "ae", "\u00f8" = "oe", "\u00e5" = "aa",
                   "\u00c6" = "Ae", "\u00d8" = "Oe", "\u00c5" = "Aa")

# PowerShell reads the names as Windows does. The script is written in UTF-8
# with a mark that says so, which PowerShell 5 needs to read the folders' own
# names right, and holds no letter that is not plain: the Danish ones are
# given by their numbers.
.pdf_copy_ascii_windows <- function(from, to, map) {
  q <- function(x) paste0("'", gsub("'", "''", x, fixed = TRUE), "'")
  danish <- paste(sprintf("-creplace [string][char]0x%04X, '%s'",
                          utf8ToInt(paste(names(.ASCII_DANISH), collapse = "")), .ASCII_DANISH),
                  collapse = " ")
  ps <- c(
    "$ErrorActionPreference = 'Stop'",
    paste("$src =", q(from)), paste("$dst =", q(to)), paste("$map =", q(map)),
    "Get-ChildItem -LiteralPath $src -File -Recurse | Where-Object { $_.Extension -ieq '.pdf' } | ForEach-Object {",
    paste("  $n = $_.BaseName", danish),
    "  $n = $n -replace '[^\\x20-\\x7E]', '_'",
    "  $new = \"$n.pdf\"; $k = 1",
    "  while (Test-Path -LiteralPath (Join-Path $dst $new)) { $k++; $new = \"$n ($k).pdf\" }",
    "  Copy-Item -LiteralPath $_.FullName -Destination (Join-Path $dst $new)",
    "  [pscustomobject]@{ file = $new; original = $_.Name }",
    "} | Export-Csv -LiteralPath $map -NoTypeInformation -Encoding UTF8")
  f <- tempfile(fileext = ".ps1")
  on.exit(unlink(f), add = TRUE)
  con <- file(f, "wb")
  writeBin(as.raw(c(0xef, 0xbb, 0xbf)), con)
  writeBin(charToRaw(enc2utf8(paste(ps, collapse = "\r\n"))), con)
  close(con)
  unlink(map)
  said <- suppressWarnings(system2("powershell", c("-NoProfile", "-NonInteractive", "-ExecutionPolicy", "Bypass",
                                                   "-File", shQuote(f)), stdout = TRUE, stderr = TRUE))
  if (!is.null(attr(said, "status")) && attr(said, "status") != 0)
    cli::cli_abort(c("PowerShell could not copy the files.", "x" = .cli_literal(paste(said, collapse = " "))))
  invisible(map)
}

# Elsewhere a name is bytes, and R can read it.
.pdf_copy_ascii_r <- function(from, to, map) {
  files <- list.files(from, "\\.pdf$", recursive = TRUE, full.names = TRUE, ignore.case = TRUE)
  base <- .ascii_name(sub("\\.pdf$", "", basename(files), ignore.case = TRUE))
  new <- character(length(files))
  for (i in seq_along(files)) {
    nm <- paste0(base[i], ".pdf")
    k <- 1L
    while (nm %in% new[seq_len(i - 1L)] || file.exists(file.path(to, nm))) {
      k <- k + 1L
      nm <- sprintf("%s (%d).pdf", base[i], k)
    }
    new[i] <- nm
    file.copy(files[i], file.path(to, nm))
  }
  utils::write.csv(data.frame(file = new, original = basename(files)), map, row.names = FALSE,
                   fileEncoding = "UTF-8")
  invisible(map)
}

# Files in the folders that R cannot read the names of. They are listed but
# not there to ask, or in no encoding; or, on Windows, not listed at all: a
# name that is not UTF-16 throughout is left out by R, and only Windows,
# counting the files itself, tells it is there.
.pdf_unreadable_names <- function(path) {
  dirs <- path[dir.exists(path)]
  if (!length(dirs)) return(0L)
  all <- list.files(dirs, recursive = TRUE, full.names = TRUE)
  bad <- !validUTF8(all)
  ok <- which(!bad)
  bad[ok] <- vapply(all[ok], function(x) tryCatch(!file.exists(x), error = function(e) TRUE), NA)
  unseen <- 0L
  if (.Platform$OS.type == "windows") {
    # Neither hidden nor system files, which R may not list either.
    n <- vapply(dirs, function(d) {
      said <- tryCatch(suppressWarnings(system2(
        "cmd", c("/c", "dir", "/b", "/s", "/a-d-h-s", shQuote(normalizePath(d, winslash = "\\"))),
        stdout = TRUE, stderr = FALSE)), error = function(e) character())
      if (!is.null(attr(said, "status"))) NA_integer_ else length(said)
    }, 1L)
    if (!anyNA(n)) unseen <- max(0L, sum(n) - length(all))
  }
  sum(bad) + unseen
}
