# Many filings, a portion at a time
#
# Every check is a statement about one filing, or one company over the years,
# so a corpus can be worked through in portions and put together again. That
# gives three things at once: a progress bar that knows how far the whole run
# is, work that grows with the number of filings and not faster, and portions
# that can be handed to several processes.
#
# One path for both: `cores = 1` runs the same portions in this session, so
# the result cannot depend on how many cores it was made with.

.check_cores <- function(cores, call = parent.frame()) {
  if (!is.numeric(cores) || length(cores) != 1 || is.na(cores) || cores < 1 ||
      cores != round(cores)) {
    have <- parallel::detectCores()
    cli::cli_abort(c(
      "{.arg cores} must be a whole number, 1 or more.",
      "i" = "This computer has {have}; leave one or two for everything else."),
      call = call)
  }
  if (cores > 1 && !requireNamespace("mirai", quietly = TRUE))
    cli::cli_abort(c(
      "{.code cores = {cores}} needs the package {.pkg mirai}.",
      "i" = "Install it with {.code install.packages(\"mirai\")}, or leave {.arg cores} out."),
      call = call)
  as.integer(cores)
}

# Run `fun` on each portion and return the results in order.
#
# `portion(i)` cuts portion i, and is called only when there is a process free
# to take it: cut up front, a corpus would be in memory twice. `size` is the
# number of filings in each, which is what the bar counts.
#
# `fun` must be a function of the package and take nothing from its
# surroundings, because another process gets only what it is handed.
#
# `name(i)` names portion i on the bar, as the file it is. What is done to it
# is said with .progress_say(), from as deep in as it is done.
.run_portions <- function(size, portion, fun, ..., label, cores = 1L, name = NULL) {
  n <- length(size)
  out <- vector("list", n)
  total <- sum(size)
  bar <- NULL
  # A single file has a bar too, when it is named: a scanned one takes minutes.
  if (total > 1 || (!is.null(name) && total == 1))
    bar <- cli::cli_progress_bar(
      total = total, clear = TRUE,
      format = paste0("{cli::col_cyan(cli::pb_spin)} ", label,
                      " {cli::pb_bar} {cli::pb_percent} ",
                      "{cli::col_grey(paste0(cli::pb_current, ' of ', cli::pb_total))}",
                      "{cli::col_grey(.time_left(cli::pb_eta))}",
                      "{cli::col_grey(cli::pb_status)}"))
  tick <- function(by = 0) if (!is.null(bar)) cli::cli_progress_update(inc = by, id = bar)
  old <- .progress$bar
  on.exit(.progress_set(old), add = TRUE)
  # What is left of the line for the status, after the bar and the counts.
  # The bar is 30 wide in cli, and the time left up to 16.
  .progress_set(bar, room = cli::console_width() - nchar(label) - 2L * nchar(total) - 64L)
  # Shown at once: the first portion can take longer than cli waits.
  tick()

  cores <- min(cores, n)
  if (cores <= 1L) {
    named <- function(i) {
      .progress$file <- if (!is.null(name)) name(i)
      .progress_say()
    }
    named(1L)
    for (i in seq_len(n)) {
      # list() around it: assigning a bare NULL would remove the element.
      out[i] <- list(.keep_warnings(fun, portion(i), ...))
      # The next file is named before the bar moves, which draws it.
      if (i < n) named(i + 1L)
      tick(size[i])
    }
  } else {
    # A profile of its own, so that daemons the caller has set up are left
    # alone, and closed again however this ends.
    mirai::daemons(cores, .compute = "cvrr")
    on.exit(mirai::daemons(0, .compute = "cvrr"), add = TRUE)
    # One thread each: the processes are the parallelism.
    ready <- quote({
      .libPaths(lib)
      loadNamespace("cvrr")
      data.table::setDTthreads(1L)
    })
    work <- quote(run(fun, d, args))
    mirai::everywhere(ready, lib = .libPaths(), .compute = "cvrr")

    running <- list()
    shown <- character()
    nxt <- 1L
    while (nxt <= n || length(running)) {
      # One more than there are processes, so none waits for this loop.
      while (nxt <= n && length(running) <= cores) {
        running[[as.character(nxt)]] <- mirai::mirai(
          work,
          run = .keep_warnings_list, fun = fun, d = portion(nxt), args = list(...),
          .compute = "cvrr")
        nxt <- nxt + 1L
      }
      done <- names(running)[!vapply(running, mirai::unresolved, logical(1))]
      for (k in done) {
        r <- running[[k]]$data
        if (mirai::is_error_value(r)) {
          why <- .cli_literal(if (mirai::is_mirai_error(r)) as.character(r) else
            paste("the process stopped, code", unclass(r)))
          # Named, so that the one file can be read again by itself.
          where <- if (!is.null(name)) .cli_literal(name(as.integer(k)))
          cli::cli_abort(c("A portion of the filings could not be processed.",
                           "x" = why,
                           "i" = if (!is.null(where)) paste("In", where),
                           "i" = "{.code cores = 1} runs the same work in this session."))
        }
        out[as.integer(k)] <- list(r)
        running[[k]] <- NULL
        tick(size[as.integer(k)])
      }
      # The other processes cannot reach the bar: it says which files they
      # have. The first in line are at work; the one after them waits.
      now <- utils::head(names(running), cores)
      if (!is.null(name) && !identical(now, shown)) {
        shown <- now
        .progress_running(vapply(as.integer(shown), name, ""))
      }
      if (!length(done)) {
        Sys.sleep(0.05)
        tick()
      }
    }
  }
  if (!is.null(bar)) cli::cli_progress_done(id = bar)

  # A warning once, not once per portion, and not lost in another process.
  said <- unique(unlist(lapply(out, `[[`, "warnings")))
  for (w in utils::head(said, 5)) cli::cli_warn("{w}")
  if (length(said) > 5) cli::cli_warn("... and {length(said) - 5} more warning{?s}.")
  lapply(out, `[[`, "value")
}

# The bar of this session, and the file it is at, for those far down in the
# reading to say what they do: "page 3 of 14 recognised". In another process
# there is no bar, and nothing is said. A status never wider than the line is
# left: a line that wraps is drawn again and again below itself.
.progress <- new.env(parent = emptyenv())

.progress_set <- function(bar, room = 30L) {
  .progress$bar <- bar
  # Where the line has no room for it, no status: better than one that wraps.
  .progress$room <- room
  .progress$file <- NULL
}

.progress_say <- function(what = NULL) {
  bar <- .progress$bar
  if (is.null(bar) || .progress$room < 15L) return(invisible())
  s <- paste(c(.progress$file, what), collapse = ": ")
  .progress_status(s)
}

.progress_running <- function(files) {
  if (is.null(.progress$bar) || .progress$room < 15L) return(invisible())
  s <- if (length(files) > 2)
    paste0(paste(files[1:2], collapse = ", "), " and ", length(files) - 2, " more") else
    paste(files, collapse = ", ")
  .progress_status(s)
}

# cli draws the bar with a message, and the portion is read with its messages
# kept down (.keep_warnings_list): the drawing says so, to be let through.
.progress_status <- function(s) {
  s <- if (nzchar(s)) paste0("  ", cli::ansi_strtrim(s, .progress$room)) else ""
  .progress$drawing <- TRUE
  on.exit(.progress$drawing <- FALSE)
  tryCatch(cli::cli_progress_update(id = .progress$bar, status = s, inc = 0),
           error = function(e) NULL)
  invisible()
}

# cli has "?" until it knows.
.time_left <- function(eta) {
  eta <- trimws(format(eta))
  if (nzchar(eta) && !startsWith(eta, "?")) paste0("  about ", eta, " left") else ""
}

.keep_warnings <- function(fun, d, ...) .keep_warnings_list(fun, d, list(...))

.keep_warnings_list <- function(fun, d, args) {
  old <- options(cvrr.in_portion = TRUE)
  on.exit(options(old))
  said <- character()
  value <- withCallingHandlers(
    do.call(fun, c(list(d), args)),
    # Messages go nowhere, but for the progress bar's own.
    message = function(m) if (!isTRUE(.progress$drawing)) invokeRestart("muffleMessage"),
    warning = function(w) {
      said <<- c(said, conditionMessage(w))
      invokeRestart("muffleWarning")
    })
  list(value = value, warnings = said)
}

# Which portion each element belongs to: groups kept whole, in their order,
# and about `about` elements in each.
.portions <- function(group, about) {
  g <- match(group, unique(group))
  n <- tabulate(g)
  as.integer(ceiling(cumsum(as.numeric(n)) / about))[g] |>
    (\(p) match(p, unique(p)))()
}
