# How the balance sheet moved over the year
#
# The balance sheet is at a point in time; its notes on fixed assets and the
# statement of changes in equity tell how it got there. Each of them is a
# sum of its own - the start, what moved, the end - and its end is a line of
# the balance sheet. Both are checked: a class whose movements do not come to
# its end, or whose end is not the line, is no figure to build on.

#' How fixed assets and equity moved over the year, and what passed
#'
#' @description
#' The fixed asset notes and the statement of changes in equity of each
#' report, one row per figure, with signs such that the start and what moved
#' come to the end; and for each report what passed: do the movements add up,
#' and is the end the line in the balance sheet?
#'
#' For fixed assets, each class (land and buildings, plant, goodwill...) has
#' the layers `cost`, `depreciation` (depreciation and impairment, as a
#' positive sum), `revaluation` and `carrying` (cost less depreciation, plus
#' revaluation: the line in the balance sheet). Disposals and the
#' depreciation reversed on them are negative. Transfers and adjustments have
#' the sign that makes their layer add up.
#'
#' For equity, each reserve (`class`) and the total (`class` `NA`) runs from
#' the start (`"opening"`) through the year (`"movement"`, by its own name in
#' `label`) to the end (`"closing"`).
#'
#' @param x What [read_pdf_accounts()] returned.
#'
#' @return A list of two tibbles:
#' \describe{
#'   \item{`status`}{one row per report: `fixed_classes` (classes of fixed
#'     assets read), `fixed_adds_up` (do all of them come from their start to
#'     their end, and is the carrying amount cost less depreciation?),
#'     `fixed_in_balance` (is the carrying amount of each the line in the
#'     balance sheet, where the balance sheet has a line for it? `NA` where
#'     none could be held against one), `reserves`, `equity_adds_up` (does
#'     each reserve and the total come from the start to the end?),
#'     `equity_in_balance` (is the equity at the end that of the balance
#'     sheet?), `verified` (all of these that could be checked hold), and
#'     `file`.}
#'   \item{`lines`}{one row per figure: `cvr`, `name`, `period_start`,
#'     `period_end`, `what` (`"fixed assets"` or `"equity"`), `category`
#'     (`"intangible"`, `"tangible"` or `"equity"`), `class` (the element of
#'     the class of fixed assets, or the reserve), `heading` (the class as
#'     printed), `layer`, `item` (`"opening"`, `"additions"`, `"disposals"`,
#'     `"transfers"`, `"charge"`, `"reversals"`, ..., `"closing"`; for equity
#'     `"opening"`, `"movement"`, `"closing"`), `label`, `value`, `adds_up`
#'     (does its layer come from start to end?), `in_balance` (for the end of
#'     a class or of equity: is it the line in the balance sheet?),
#'     `verified`, `page` and `file`.}
#' }
#'
#' @seealso [pdf_detail()] for the balance sheet line by line,
#'   [read_pdf_movements()] for the fixed asset notes alone.
#' @examples
#' \dontrun{
#' a <- read_pdf_accounts("internt", all = TRUE)
#' m <- pdf_movements(a)
#' m$status
#'
#' # Additions to fixed assets that are verified, by class
#' x <- m$lines[m$lines$verified & m$lines$item == "additions", ]
#' aggregate(value ~ name + period_end + class, data = x, sum)
#' }
#' @export
pdf_movements <- function(x) {
  if (!is.list(x) || !all(c("reports", "accounts") %in% names(x)))
    cli::cli_abort("{.arg x} must be what {.fn read_pdf_accounts} returned.")
  r <- x$reports
  l <- pdf_lines(x, "actual", .places = TRUE)
  l <- l[is.na(l$member) | l$statement == "equity", , drop = FALSE]
  bal <- l[l$statement %in% c("assets", "liabilities") & l$part == "statement", , drop = FALSE]
  fixed <- .pdf_roll_fixed(x$movements, r, bal)
  equity <- .pdf_roll_equity(l, r, bal)
  lines <- rbind(fixed, equity)
  lines <- lines[order(match(lines$cvr, unique(r$cvr)), lines$name, lines$period_end,
                       lines$what, lines$category, lines$class, match(lines$layer, .PDF_LAYERS),
                       lines$order), , drop = FALSE]
  lines$order <- NULL

  status <- do.call(rbind, lapply(seq_len(nrow(r)), function(k) {
    f <- fixed[fixed$file %in% r$file[k] & fixed$period_end %in% r$period_end[k], , drop = FALSE]
    e <- equity[equity$file %in% r$file[k] & equity$period_end %in% r$period_end[k], , drop = FALSE]
    all_or_na <- function(v) { v <- v[!is.na(v)]; if (length(v)) all(v) else NA }
    ib <- function(z) { v <- z$in_balance[!is.na(z$in_balance)]; if (length(v)) all(v) else NA }
    s <- data.frame(
      cvr = r$cvr[k], name = r$name[k], period_start = r$period_start[k], period_end = r$period_end[k],
      fixed_classes = length(unique(f$class)), fixed_adds_up = all_or_na(f$adds_up),
      fixed_in_balance = ib(f), reserves = length(unique(e$class[!is.na(e$class)])),
      equity_adds_up = all_or_na(e$adds_up), equity_in_balance = ib(e),
      stringsAsFactors = FALSE)
    checked <- unlist(s[c("fixed_adds_up", "fixed_in_balance", "equity_adds_up", "equity_in_balance")])
    s$verified <- if (all(is.na(checked))) NA else all(checked, na.rm = TRUE)
    s$file <- r$file[k]
    s
  }))
  if (is.null(status)) status <- data.frame(
    cvr = character(), name = character(), period_start = as.Date(character()),
    period_end = as.Date(character()), fixed_classes = integer(), fixed_adds_up = logical(),
    fixed_in_balance = logical(), reserves = integer(), equity_adds_up = logical(),
    equity_in_balance = logical(), verified = logical(), file = character(), stringsAsFactors = FALSE)
  rownames(lines) <- NULL
  rownames(status) <- NULL
  list(status = tibble::as_tibble(status), lines = tibble::as_tibble(lines))
}

.PDF_LAYERS <- c("cost", "revaluation", "depreciation", "carrying", "equity")
.PDF_ITEMS <- c("opening", "additions", "disposals", "transfers", "adjustments", "revaluations",
                "charge", "reversals", "movement", "closing")

.pdf_roll_skeleton <- function() {
  data.frame(cvr = character(), name = character(), period_start = as.Date(character()),
             period_end = as.Date(character()), what = character(), category = character(),
             class = character(), heading = character(), layer = character(), item = character(),
             label = character(), value = numeric(), adds_up = logical(), in_balance = logical(),
             verified = logical(), page = integer(), file = character(), order = integer(),
             stringsAsFactors = FALSE)
}

# Is v the line with element el in the balance sheet of that company and date?
.pdf_roll_in_balance <- function(bal, cvr, end, el, v, unit = 1) {
  y <- bal$value[bal$cvr %in% cvr & bal$period_end %in% end & bal$element %in% el]
  if (!length(y) || is.na(v)) return(NA)
  any(abs(y - v) <= pmax(1.01, ifelse(unit > 1, 0.501 * unit, 0)))
}

.pdf_roll_fixed <- function(m, r, bal) {
  if (is.null(m) || !nrow(m)) return(.pdf_roll_skeleton())
  m <- as.data.frame(m)
  m$name <- r$name[match(m$id, r$id)]
  m$period_start <- r$period_start[match(m$id, r$id)]
  out <- lapply(split(seq_len(nrow(m)), paste(m$id, m$class, m$heading)), function(i) {
    z <- m[i, , drop = FALSE]
    z$value <- abs(z$value)
    z$adds_up <- NA
    room <- function(v) max(1.01, 0.501 * max(z$unit) * length(v))
    # Each layer from its start to its end. What is taken out is negative;
    # what is moved or adjusted has the sign that makes the layer add up.
    for (ly in c("cost", "depreciation", "revaluation")) {
      j <- which(z$layer == ly)
      if (!length(j)) next
      out_items <- z$item[j] %in% c("disposals", "reversals")
      z$value[j][out_items] <- -z$value[j][out_items]
      open <- j[z$item[j] == "opening"]
      close <- j[z$item[j] == "closing"]
      if (length(open) != 1 || length(close) != 1) next
      flow <- setdiff(j, c(open, close))
      either <- flow[z$item[flow] %in% c("transfers", "adjustments", "revaluations")]
      signs <- if (length(either) && length(either) <= 6)
        as.matrix(expand.grid(rep(list(c(1, -1)), length(either)))) else matrix(1, 1, length(either))
      ok <- FALSE
      for (g in seq_len(nrow(signs))) {
        v <- z$value
        v[either] <- signs[g, ] * v[either]
        if (abs(v[open] + sum(v[flow]) - v[close]) <= room(c(open, flow))) {
          z$value <- v
          ok <- TRUE
          break
        }
      }
      z$adds_up[j] <- ok
    }
    # The carrying amount is cost less depreciation, plus any revaluation.
    car <- which(z$layer == "carrying" & z$item == "closing")
    if (length(car) == 1) {
      end_of <- function(ly) { k <- which(z$layer == ly & z$item == "closing"); if (length(k)) z$value[k[1]] else 0 }
      if (any(z$layer == "cost" & z$item == "closing")) {
        z$adds_up[car] <- abs(end_of("cost") - end_of("depreciation") + end_of("revaluation") - z$value[car]) <=
          room(1:3)
      }
    }
    z$in_balance <- NA
    if (length(car) == 1)
      z$in_balance[car] <- .pdf_roll_in_balance(bal, z$cvr[car], z$period_end[car], z$class[car],
                                                z$value[car], z$unit[car])
    data.frame(cvr = z$cvr, name = z$name, period_start = z$period_start, period_end = z$period_end,
               what = "fixed assets", category = z$category, class = z$class, heading = z$heading,
               layer = z$layer, item = z$item, label = z$label, value = z$value,
               adds_up = z$adds_up, in_balance = z$in_balance,
               verified = z$reconciled %in% TRUE & !z$adds_up %in% FALSE & !z$in_balance %in% FALSE,
               page = z$page, file = z$file, order = match(z$item, .PDF_ITEMS),
               stringsAsFactors = FALSE)
  })
  out <- do.call(rbind, out)
  if (is.null(out)) .pdf_roll_skeleton() else out
}

.pdf_roll_equity <- function(l, r, bal) {
  e <- l[l$statement == "equity" & l$scenario == "actual", , drop = FALSE]
  if (!nrow(e)) return(.pdf_roll_skeleton())
  out <- list()
  for (k in seq_len(nrow(r))) {
    end <- r$period_end[k]
    if (is.na(end)) next
    z <- e[e$id %in% r$id[k] & e$basis == "parent", , drop = FALSE]
    start <- if (is.na(r$period_start[k])) .pdf_years_later(end, -1L) + 1 else r$period_start[k]
    # The year of the report: its movements, its end, and the start of it.
    z <- z[(z$period_end %in% end) | (z$period_end %in% (start - 1) & is.na(z$period_start)), , drop = FALSE]
    if (!nrow(z)) next
    first <- length(out) + 1L
    for (g in split(seq_len(nrow(z)), ifelse(is.na(z$member), "\r", z$member))) {
      y <- z[g, , drop = FALSE]
      y <- y[order(y$line), , drop = FALSE]
      # Two years may stand one after the other in one column: the year
      # starts at the last start.
      at <- which(y$period_end == start - 1)
      if (length(at)) y <- y[max(at):nrow(y), , drop = FALSE]
      n <- nrow(y)
      item <- rep("movement", n)
      if (length(at)) item[1] <- "opening"
      item[n] <- "closing"
      open <- which(item == "opening")
      ok <- if (length(open) == 1 && n >= 2)
        abs(y$value[open] + sum(y$value[item == "movement"]) - y$value[n]) <= max(1.01, 0.501 * n) |
          (all(y$value %% 1000 == 0) & abs(y$value[open] + sum(y$value[item == "movement"]) - y$value[n]) <= 501 * n)
      else NA
      inb <- rep(NA, n)
      if (all(is.na(y$member)))
        inb[n] <- .pdf_roll_in_balance(bal[bal$basis == "parent", , drop = FALSE], y$cvr[n], end, "Equity", y$value[n],
                                       if (all(y$value %% 1000 == 0)) 1000 else 1)
      out[[length(out) + 1L]] <- data.frame(
        cvr = y$cvr, name = y$name, period_start = start, period_end = end, what = "equity",
        category = "equity", class = y$member, heading = y$member, layer = "equity", item = item,
        label = y$label, value = y$value, adds_up = ok, in_balance = inb,
        verified = y$verified & !ok %in% FALSE & !inb %in% FALSE,
        page = y$page, file = y$file, order = seq_len(n), stringsAsFactors = FALSE)
    }
    # With no column for the total, the reserves together are the equity.
    mine <- if (length(out) >= first) seq(first, length(out)) else integer()
    if (length(mine) && !any(vapply(out[mine], function(o) all(is.na(o$class)), NA))) {
      ends <- unlist(lapply(out[mine], function(o) o$value[o$item == "closing"]))
      inb <- .pdf_roll_in_balance(bal[bal$basis == "parent", , drop = FALSE], r$cvr[k], end, "Equity",
                                  sum(ends), if (all(ends %% 1000 == 0)) 1000 * length(ends) else length(ends))
      for (o in mine) {
        at <- out[[o]]$item == "closing"
        out[[o]]$in_balance[at] <- inb
        out[[o]]$verified[at] <- out[[o]]$verified[at] & !inb %in% FALSE
      }
    }
  }
  out <- do.call(rbind, out)
  if (is.null(out)) .pdf_roll_skeleton() else out
}
