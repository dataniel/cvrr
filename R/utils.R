# The columns of `cols` that `x` has, as a plain data frame. A fact table has
# fifty columns and attributes of its own, and every subset of it copies them
# all: a check that reads ten starts by leaving the rest behind.
.plain <- function(x, cols) {
  cols <- intersect(unique(cols), names(x))
  d <- lapply(stats::setNames(cols, cols), function(v) x[[v]])
  attr(d, "row.names") <- .set_row_names(nrow(x))
  class(d) <- "data.frame"
  d
}

# A number for each combination of the columns of `d`, given in the order the
# combinations appear. Pasting the columns to a key says the same, and builds
# a string for every row to do it.
.group_id <- function(d) {
  id <- NULL
  for (v in unname(as.list(d))) {
    k <- match(v, unique(v))
    if (is.null(id)) id <- k else {
      both <- id + max(id, 0) * (k - 1)
      id <- match(both, unique(both))
    }
  }
  id
}

.format_elapsed <- function(x) {
  secs <- as.numeric(x, units = "secs")
  if (secs < 1) paste0(round(secs * 1000), "ms")
  else if (secs < 60) paste0(round(secs, 1), "s")
  else paste0(round(secs / 60, 1), "m")
}

# Hyperlink a path for cli messages: displays `text` (the path as given by
# default), but links to the absolute path so the link resolves regardless of
# the working directory. RStudio's console only opens file:// links in the
# editor (directories fail silently), so directories become run-links there,
# opening the folder in the file explorer instead. The run-link code must be
# `pkg::fun(args)` from a loaded package -- RStudio refuses anything else,
# including `:::` -- so it goes through utils::browseURL(), which is always
# loaded and hands a local directory to the system file manager. Falls back
# to plain text in terminals without hyperlink support.
.path_link <- function(path, text = path) {
  abs <- normalizePath(path, winslash = "/", mustWork = FALSE)
  if (dir.exists(path) && Sys.getenv("RSTUDIO") == "1")
    return(cli::format_inline("{.run [{text}](utils::browseURL('{abs}'))}"))
  cli::style_hyperlink(text, paste0("file://", abs))
}
