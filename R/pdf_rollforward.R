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
#' @param x What [pdf_verify()] returned.
#' @param .lines For use within the package: the lines of `x` as they were
#'   printed, where the caller has them already.
#'
#' @return A list of two tibbles:
#' \describe{
#'   \item{`status`}{one row per company and year: `fixed_classes` (classes
#'     of fixed assets read), `fixed_adds_up` (do all of them come from their
#'     start to their end, and is the carrying amount cost less
#'     depreciation?), `fixed_in_balance` (is the carrying amount of each the
#'     line in the balance sheet, at the end of the year and at its start,
#'     where the balance sheet has a line for it? `NA` where none could be
#'     held against one), `reserves`, `equity_adds_up` (does each reserve and
#'     the total come from the start to the end?), `equity_in_balance` (is the
#'     equity at the end that of the balance sheet?), `verified` (all of these
#'     that could be checked hold), `file`, and `copies` (the reports read for
#'     that company and year: the same accounts read twice, as the public
#'     report and the internal one, are set out once, from the verified copy,
#'     then the one with most classes).}
#'   \item{`lines`}{one row per figure: `cvr`, `name`, `period_start`,
#'     `period_end`, `basis` (`"parent"` or `"consolidated"`), `what`
#'     (`"fixed assets"` or `"equity"`), `category`
#'     (`"intangible"`, `"tangible"` or `"equity"`), `class` (the element of
#'     the class of fixed assets, or the reserve), `heading` (the class as
#'     printed), `layer`, `item` (`"opening"`, `"additions"`, `"disposals"`,
#'     `"transfers"`, `"charge"`, `"reversals"`, ..., `"closing"`; for equity
#'     `"opening"`, `"movement"`, `"closing"`), `label`, `value`, `adds_up`
#'     (does its layer come from start to end?), `in_balance` (for the end of
#'     a class or of equity: is it the line in the balance sheet? For the
#'     start of a class: is cost less depreciation at the start the line a
#'     year before? A start read as a movement, or a movement as the start,
#'     is told by that; and a layer with no start is worked out back from its
#'     end, with no `label` or `page`, where that makes it so. Two classes that
#'     are one line in the balance sheet are held against it together),
#'     `verified` (a class can be though its start is not the line a year
#'     before, where it says "1. januar" itself: then the company has moved
#'     something or put last year right), `page` and `file`.}
#' }
#'
#' @seealso [pdf_detail()] for the balance sheet line by line,
#'   [read_pdf_movements()] for the fixed asset notes alone.
#' @examples
#' \dontrun{
#' a <- pdf_verify(pdf_text("internt"))
#' m <- pdf_movements(a)
#' m$status
#'
#' # Additions to fixed assets that are verified, by class
#' x <- m$lines[m$lines$verified & m$lines$item == "additions", ]
#' aggregate(value ~ name + period_end + class, data = x, sum)
#' }
#' @keywords internal
pdf_movements <- function(x, .lines = NULL) {
  if (!is.list(x) || !all(c("reports", "accounts") %in% names(x)))
    cli::cli_abort("{.arg x} must be what {.fn pdf_verify} returned.")
  r <- x$reports
  l <- if (is.null(.lines)) pdf_lines(x, "actual", .places = TRUE) else .lines
  l <- l[is.na(l$member) | l$statement == "equity", , drop = FALSE]
  bal <- l[l$statement %in% c("assets", "liabilities") & l$part == "statement", , drop = FALSE]
  fixed <- .pdf_roll_fixed(x$movements, r, bal)
  equity <- .pdf_roll_equity(l, r, bal)
  lines <- rbind(fixed, equity)
  lines <- lines[order(match(lines$cvr, unique(r$cvr)), lines$name, lines$period_end,
                       lines$what, lines$basis, lines$category, lines$class, lines$heading,
                       match(lines$layer, .PDF_LAYERS), lines$order), , drop = FALSE]
  lines$order <- NULL

  status <- do.call(rbind, lapply(seq_len(nrow(r)), function(k) {
    f <- fixed[fixed$file %in% r$file[k] & fixed$period_end %in% r$period_end[k], , drop = FALSE]
    e <- equity[equity$file %in% r$file[k] & equity$period_end %in% r$period_end[k], , drop = FALSE]
    all_or_na <- function(v) { v <- v[!is.na(v)]; if (length(v)) all(v) else NA }
    ib <- function(z) { v <- z$in_balance[!is.na(z$in_balance)]; if (length(v)) all(v) else NA }
    s <- data.frame(
      cvr = r$cvr[k], name = r$name[k], period_start = r$period_start[k], period_end = r$period_end[k],
      fixed_classes = length(unique(ifelse(is.na(f$class), f$heading, f$class))), fixed_adds_up = all_or_na(f$adds_up),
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
  # The same accounts read twice, as the public report and the internal one,
  # are set out once, or each addition is counted twice: from the copy that
  # is verified, then the one with most classes and reserves.
  if (nrow(status)) {
    who <- paste(ifelse(is.na(status$cvr), paste0("name:", status$name), status$cvr), status$period_end)
    o <- order(!status$verified %in% TRUE, -(status$fixed_classes + status$reserves), seq_len(nrow(status)))
    status$copies <- as.vector(table(who)[who])
    status <- status[o, , drop = FALSE][!duplicated(who[o]), , drop = FALSE]
    status <- status[order(match(status$cvr, unique(r$cvr)), status$period_end), , drop = FALSE]
    lines <- lines[paste(lines$file, lines$period_end) %in% paste(status$file, status$period_end), , drop = FALSE]
  } else status$copies <- integer()
  rownames(lines) <- NULL
  rownames(status) <- NULL
  list(status = tibble::as_tibble(status), lines = tibble::as_tibble(lines))
}

.PDF_LAYERS <- c("cost", "revaluation", "depreciation", "carrying", "equity")
.PDF_ITEMS <- c("opening", "additions", "disposals", "transfers", "adjustments", "revaluations",
                "charge", "reversals", "movement", "closing")

.pdf_roll_skeleton <- function() {
  data.frame(cvr = character(), name = character(), period_start = as.Date(character()),
             period_end = as.Date(character()), basis = character(), what = character(), category = character(),
             class = character(), heading = character(), layer = character(), item = character(),
             label = character(), value = numeric(), adds_up = logical(), in_balance = logical(),
             verified = logical(), page = integer(), file = character(), order = integer(),
             stringsAsFactors = FALSE)
}

# The lines of the balance sheet that a class is: by its element, and one the
# taxonomy has no name for by its own, as fishing quotas are.
.pdf_roll_lines <- function(bal, cvr, end, basis, el, heading = NA) {
  k <- bal$cvr %in% cvr & bal$period_end %in% end & bal$basis %in% basis
  if (!is.na(el)) return(which(k & bal$element %in% el))
  if (is.na(heading) || is.null(bal$label)) return(integer())
  which(k & .pdf_label_key(bal$label) %in% .pdf_label_key(heading))
}

# Is v the line with element el in the balance sheet of that company and date?
.pdf_roll_in_balance <- function(bal, cvr, end, el, v, unit = 1) {
  y <- bal$value[bal$cvr %in% cvr & bal$period_end %in% end & bal$element %in% el]
  if (!length(y) || is.na(v)) return(NA)
  any(abs(y - v) <= pmax(1.01, ifelse(unit > 1, 0.501 * unit, 0)))
}

# The start of a class is the end of the year before: cost less depreciation,
# with write-ups, at the start is the line of the balance sheet a year
# earlier. Where it is not, the start may have been read as a movement, or a
# movement as the start, for the sums of a layer are the same either way:
# the one line that makes the start right is taken. A layer with no start at
# all, as a note that begins with the additions, is worked out back from its
# end, and taken where that makes the start right. Over 149 public reports,
# 172 classes that were verified could be held against the year before: 160
# held. Of the 12 that did not, the write-ups at the start were read as made
# in the year in three, the charge for the year as the start in one, the
# figures were a thousand times too large in one, two were a krone or more
# apart in print, and four were two columns of one class. Held to the year
# before, 232 classes were verified instead of 230, with the same share of
# their figures as filed (97 per cent), and the one taken out was the one a
# thousand times too large. `ok` is NA where the balance sheet has no line
# for the class a year before.
.pdf_roll_start <- function(z, bal) {
  none <- list(z = z, ok = NA)
  if (is.null(bal) || !nrow(bal)) return(none)
  end <- if (is.na(z$period_start[1])) .pdf_years_later(z$period_end[1], -1L) else z$period_start[1] - 1
  y <- bal$value[.pdf_roll_lines(bal, z$cvr[1], end, z$basis[1], z$class[1], z$heading[1])]
  y <- y[!is.na(y)]
  if (!length(y)) return(none)
  sign <- c(cost = 1, depreciation = -1, revaluation = 1)
  # A note that follows the carrying amount itself has its start in print.
  first <- z$layer == "carrying" & z$item == "opening"
  if (any(first))
    return(list(z = z, ok = any(abs(y - z$value[first][1]) <= pmax(1.01, 0.501 * ifelse(max(z$unit) > 1, max(z$unit), 0)))))
  # Two columns of one class, as the group and the parent: no one start.
  if (any(table(z$layer[z$item == "opening"]) > 1) || any(table(z$layer[z$item == "closing"]) > 1)) return(none)
  # Each figure rounded, and now and then a krone or two apart from the
  # balance sheet in print: 2 kr. in one public report, 21 kr. of 29,084 in
  # another, where the filing has the note's. A line read another way must
  # make it so to the rounding.
  fits <- function(zz, strict = FALSE, o = zz$item == "opening") {
    o <- o & zz$layer %in% names(sign)
    tol <- pmax(3.01, 1.503 * max(z$unit), if (strict) 0 else 0.001 * abs(y))
    any(abs(y - sum(zz$value[o] * sign[zz$layer[o]])) <= tol)
  }
  if (fits(z)) return(list(z = z, ok = TRUE))
  # "Regulering primo": the start was put right in the year, and so was the year
  # before in the balance sheet.
  redone <- z$item == "adjustments" & .says(.PDF_WORDS$opening, tolower(z$label))
  if (any(redone)) {
    zz <- z
    zz$value[redone] <- zz$solved[redone]
    if (fits(zz, strict = TRUE, o = redone | zz$item == "opening")) return(list(z = z, ok = TRUE))
  }
  # One line the other way round.
  moved <- c(cost = "additions", depreciation = "charge", revaluation = "revaluations")
  for (ly in names(sign)) {
    j <- which(z$layer == ly)
    o <- j[z$item[j] == "opening"]
    cand <- if (length(o)) o[1] else j[!z$item[j] %in% "closing"]
    for (k in cand) {
      zz <- z
      zz$item[k] <- if (length(o)) moved[[ly]] else "opening"
      if (fits(zz, strict = TRUE)) return(list(z = zz, ok = TRUE))
    }
  }
  # A layer with no start: its end less what came and went in the year.
  zz <- z
  for (ly in names(sign)) {
    j <- which(zz$layer == ly)
    cl <- j[zz$item[j] == "closing"]
    if (!length(j) || any(zz$item[j] == "opening") || length(cl) != 1) next
    mv <- setdiff(j, cl)
    open <- zz$value[cl] - sum(ifelse(zz$item[mv] %in% c("disposals", "reversals"), -1, 1) * zz$value[mv])
    if (open <= 0) next
    new <- zz[cl, , drop = FALSE]
    new$item <- "opening"
    new$value <- open
    new$solved <- open
    new$label <- NA_character_
    new$page <- NA_integer_
    zz <- rbind(new, zz)
  }
  if (nrow(zz) > nrow(z) && fits(zz, strict = TRUE)) return(list(z = zz, ok = TRUE))
  list(z = z, ok = FALSE)
}

.pdf_roll_fixed <- function(m, r, bal) {
  if (is.null(m) || !nrow(m)) return(.pdf_roll_skeleton())
  m <- as.data.frame(m)
  m$name <- r$name[match(m$id, r$id)]
  m$period_start <- r$period_start[match(m$id, r$id)]
  # Made without the place of each column, by an earlier version of the package.
  if (is.null(m$basis)) m$basis <- "parent"
  if (is.null(m$column)) m$column <- match(paste(m$class, m$heading), unique(paste(m$class, m$heading)))
  if (is.null(m$table)) m$table <- 1L
  out <- lapply(split(seq_len(nrow(m)), paste(m$id, m$basis, m$class, m$heading, ifelse(is.na(m$class), paste(m$page, m$table, m$column), ""))),
                function(i) {
    z <- m[i, , drop = FALSE]
    # The signs the note was read with, where the usual ones do not add up.
    z$solved <- z$value
    z$value <- abs(z$value)
    z$adds_up <- NA
    room <- function(v) max(1.01, 0.501 * max(z$unit) * length(v))
    start <- .pdf_roll_start(z, bal)
    z <- start$z
    # A layer with a start and no end in print ends where its start and what
    # moved take it, as the note was read; the carrying amount and the
    # balance sheet tell whether that is so.
    for (ly in c("cost", "depreciation", "revaluation")) {
      j <- which(z$layer == ly)
      o <- j[z$item[j] == "opening"]
      if (length(o) != 1 || any(z$item[j] == "closing")) next
      new <- z[o, , drop = FALSE]
      new$item <- "closing"
      new$value <- abs(sum(z$solved[j]))
      new$solved <- new$value
      new$label <- NA_character_
      new$page <- NA_integer_
      z <- rbind(z, new)
    }
    # Each layer from its start to its end. What is taken out is negative;
    # what is moved or adjusted has the sign that makes the layer add up.
    for (ly in c("cost", "depreciation", "revaluation", "carrying")) {
      j <- which(z$layer == ly)
      if (!length(j) || ly == "carrying" && length(j) == 1) next
      out_items <- z$item[j] %in% c("disposals", "reversals", if (ly == "carrying") "charge")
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
      # As the note was read: a write-up named as a reversal that went up.
      if (!ok) {
        v <- z$value
        v[flow] <- z$solved[flow]
        if (abs(v[open] + sum(v[flow]) - v[close]) <= room(c(open, flow))) {
          z$value <- v
          ok <- TRUE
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
    if (length(car) == 1) {
      y <- bal$value[.pdf_roll_lines(bal, z$cvr[car], z$period_end[car], z$basis[car], z$class[car], z$heading[car])]
      if (length(y) && !is.na(z$value[car]))
        z$in_balance[car] <- any(abs(y - z$value[car]) <= pmax(1.01, ifelse(z$unit[car] > 1, 0.501 * z$unit[car], 0)))
    }
    z$in_balance[z$item == "opening"] <- start$ok
    # A start that is not the year before is the company's doing where the lines
    # say that they are the start: something was moved between two classes, or
    # last year was put right. Where they do not say, it may be misread.
    first <- z$item == "opening"
    z$said <- any(first) && all(.says(.PDF_WORDS$opening, tolower(z$label[first])))
    # What was left at the start of the year follows from the rest, and a layer
    # that comes to its end from nothing began with nothing.
    if (length(car) == 1 && !any(z$layer == "carrying" & first)) {
      at <- vapply(c("cost", "revaluation", "depreciation"), function(ly) {
        j <- which(z$layer == ly)
        if (any(z$item[j] == "opening")) return(z$value[j][z$item[j] == "opening"][1])
        end <- z$item[j] == "closing"
        if (length(j) && (sum(end) != 1 || abs(sum(z$value[j][!end]) - z$value[j][end]) > room(j))) NA_real_ else 0
      }, 1)
      left <- at[["cost"]] + at[["revaluation"]] - at[["depreciation"]]
      if (!is.na(left) && left >= -room(1:3)) {
        new <- z[car, , drop = FALSE]
        new$item <- "opening"
        new$value <- left
        new$label <- NA_character_
        new$page <- NA_integer_
        new$adds_up <- NA
        new$in_balance <- start$ok
        z <- rbind(z, new)
      }
    }
    data.frame(cvr = z$cvr, name = z$name, period_start = z$period_start, period_end = z$period_end, basis = z$basis,
               what = "fixed assets", category = z$category, class = z$class, heading = z$heading,
               layer = z$layer, item = z$item, label = z$label, value = z$value,
               adds_up = z$adds_up, in_balance = z$in_balance,
               verified = z$reconciled %in% TRUE, page = z$page, file = z$file, order = match(z$item, .PDF_ITEMS),
               unit = z$unit, said = z$said, stringsAsFactors = FALSE)
  })
  out <- do.call(rbind, out)
  if (is.null(out)) return(.pdf_roll_skeleton())
  out <- .pdf_roll_together(out, bal)
  out$verified <- out$verified & !out$adds_up %in% FALSE &
    !(out$in_balance %in% FALSE & !(out$item == "opening" & out$said))
  out[c("unit", "said")] <- NULL
  out
}

# The balance sheet has fewer lines than the note has classes: "Andre anl\u00e6g"
# there may be the equipment and the ships of the note. A class that is not the
# line it is called after, together with others of the same report that have no
# line of their own, or are called the same, may be. Of the 627 classes in 360
# public reports, 35 were not their line, and in 7 of those this was why, to the
# krone.
.pdf_roll_together <- function(out, bal) {
  class <- paste(out$class, out$heading)
  for (g in split(seq_len(nrow(out)), paste(out$file, out$period_end, out$basis))) {
    for (item in c("closing", "opening")) {
      i <- g[out$item[g] == item & out$layer[g] == "carrying"]
      off <- i[out$in_balance[i] %in% FALSE & !is.na(out$class[i])]
      if (!length(off)) next
      v <- tapply(out$value[i], class[i], sum)
      state <- tapply(out$in_balance[i], class[i], function(s) if (any(s %in% FALSE)) FALSE else if (all(is.na(s))) NA else TRUE)
      room <- 1.5 * max(out$unit[i]) * length(v) + 2
      first <- off[1]
      end <- if (item == "closing") out$period_end[first] else if (is.na(out$period_start[first]))
        .pdf_years_later(out$period_end[first], -1L) else out$period_start[first] - 1
      for (el in unique(out$class[off])) {
        y <- bal$value[.pdf_roll_lines(bal, out$cvr[first], end, out$basis[first], el)]
        own <- unique(class[i[out$class[i] %in% el]])
        spare <- setdiff(names(v)[v != 0 & !state %in% TRUE], own)
        if (!length(y) || length(spare) > 6) next
        sets <- c(list(character()), unlist(lapply(seq_along(spare), function(n) utils::combn(spare, n, simplify = FALSE)),
                                            recursive = FALSE))
        for (s in sets) if (length(own) + length(s) > 1 && any(abs(y - sum(v[c(own, s)])) <= room)) {
          out$in_balance[g[out$item[g] == item & class[g] %in% c(own, s) &
                             (item == "opening" | out$layer[g] == "carrying")]] <- TRUE
          state[c(own, s)] <- TRUE
          break
        }
      }
    }
  }
  out
}

.pdf_roll_equity <- function(l, r, bal) {
  # The notes to it, as last year in a table of its own, are no part of it.
  e <- l[l$statement == "equity" & l$part == "statement" & l$scenario == "actual", , drop = FALSE]
  if (!nrow(e)) return(.pdf_roll_skeleton())
  out <- list()
  # The statement of the parent and that of the group, each by itself.
  runs <- expand.grid(basis = c("parent", "consolidated"), k = seq_len(nrow(r)), stringsAsFactors = FALSE)
  runs <- runs[paste(runs$basis, r$id[runs$k]) %in% paste(e$basis, e$id), , drop = FALSE]
  for (run in seq_len(nrow(runs))) {
    k <- runs$k[run]
    whose <- bal[bal$basis == runs$basis[run], , drop = FALSE]
    end <- r$period_end[k]
    if (is.na(end)) next
    z <- e[e$id %in% r$id[k] & e$basis == runs$basis[run], , drop = FALSE]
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
        inb[n] <- .pdf_roll_in_balance(whose, y$cvr[n], end, "Equity", y$value[n], if (all(y$value %% 1000 == 0)) 1000 else 1)
      out[[length(out) + 1L]] <- data.frame(
        cvr = y$cvr, name = y$name, period_start = start, period_end = end, basis = y$basis, what = "equity",
        category = "equity", class = y$member, heading = y$member, layer = "equity", item = item,
        label = y$label, value = y$value, adds_up = ok, in_balance = inb,
        verified = y$verified & !ok %in% FALSE & !inb %in% FALSE,
        page = y$page, file = y$file, order = seq_len(n), stringsAsFactors = FALSE)
    }
    # With no column for the total, the reserves together are the equity.
    mine <- if (length(out) >= first) seq(first, length(out)) else integer()
    if (length(mine) && !any(vapply(out[mine], function(o) all(is.na(o$class)), NA))) {
      ends <- unlist(lapply(out[mine], function(o) o$value[o$item == "closing"]))
      inb <- .pdf_roll_in_balance(whose, r$cvr[k], end, "Equity", sum(ends),
                                  if (all(ends %% 1000 == 0)) 1000 * length(ends) else length(ends))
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
