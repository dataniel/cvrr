# The printed and the filed accounts, held against each other and put together
#
# pdf_extract() and xbrl_extract() give the same statement in the same shape.
# Where a company has both, each figure the two have in common can be held
# against the other, and what one leaves out can be had from the other: the
# filing for the lines it tagged, the PDF for what it specified underneath
# and for the lines the filing left out.

#' Hold the printed accounts against the filed
#'
#' @description
#' For each report that is both read from a PDF and filed in XBRL, each line
#' of [pdf_extract()] against the same line in the filing: the same element,
#' or the lines of the filing it is made of. Which agree, which do not, and
#' which are in one of them only.
#'
#' The filing has the lines of the statements and the PDF what is under them
#' as well, so a line of the PDF is held against the filing's line with its
#' element, or where the filing has none, against the sum of the lines under
#' it in the taxonomy, and the other way round.
#'
#' @param x What [pdf_verify()] returned.
#' @param xbrl What [read_reports()] returned, or a tibble from [read_xbrl()].
#' @param what `"income"`, `"balance"` or `"cash_flow"`.
#'
#' @return A tibble, one row per report and line: `cvr`, `name`,
#'   `period_end`, `basis`, `element`, `label`, `pdf`, `xbrl`, `difference`
#'   and `status`: `"agree"`, `"differ"`, `"only pdf"` (a line the filing has
#'   no element for, nor any under it) or `"only xbrl"`. In
#'   `attr(, "status")` one row per report: how many agree, differ and are in
#'   one only. Amounts are signed as in [pdf_extract()].
#'
#' @seealso [pdf_extract()] with `xbrl` to put the two together.
#' @examples
#' \dontrun{
#' filed <- read_reports("materiale/xbrl")
#' a <- pdf_verify(pdf_text("materiale/pdf"), xbrl = filed)
#' cmp <- pdf_compare(a, filed, "balance")
#' attr(cmp, "status")
#' cmp[cmp$status == "differ", ]
#' }
#' @export
pdf_compare <- function(x, xbrl, what = c("income", "balance", "cash_flow")) {
  what <- match.arg(what)
  p <- pdf_extract(x, what, verified = FALSE)
  q <- xbrl_extract(xbrl, what, verified = FALSE)
  all_x <- .xbrl_all_lines(xbrl, what)
  out <- list()
  keys <- unique(rbind(p[c("cvr", "period_end", "basis")], q[c("cvr", "period_end", "basis")]))
  keys <- keys[!is.na(keys$cvr), , drop = FALSE]
  keys <- keys[paste(keys$cvr, keys$period_end) %in% paste(p$cvr, p$period_end) &
                 paste(keys$cvr, keys$period_end) %in% paste(q$cvr, q$period_end), , drop = FALSE]
  for (k in seq_len(nrow(keys))) {
    pk <- p[p$cvr %in% keys$cvr[k] & p$period_end == keys$period_end[k] & p$basis %in% keys$basis[k], ]
    xk <- all_x[all_x$cvr %in% keys$cvr[k] & all_x$period_end == keys$period_end[k] &
                  all_x$basis %in% keys$basis[k], ]
    if (!nrow(pk) || !nrow(xk)) next
    # The lines of the PDF: its details and its statement lines, by element.
    pe <- .pdf_compare_lines(pk)
    rows <- lapply(seq_len(nrow(pe)), function(i) {
      e <- pe$element[i]
      xv <- .xbrl_value_of(e, xk, what)
      data.frame(element = e, label = pe$label[i], pdf = pe$value[i], xbrl = xv,
                 stringsAsFactors = FALSE)
    })
    rows <- do.call(rbind, rows)
    # What the filing has that the PDF has no line for.
    seen <- unique(c(rows$element, .xbrl_under_any(rows$element, xk$elementid, what)))
    left <- xk[!xk$elementid %in% seen & xk$is_line, , drop = FALSE]
    if (nrow(left))
      rows <- rbind(rows, data.frame(element = left$elementid, label = left$label, pdf = NA_real_,
                                     xbrl = left$signed, stringsAsFactors = FALSE))
    if (is.null(rows) || !nrow(rows)) next
    room <- pmax(1.01, 0.0005 * abs(rows$xbrl), ifelse(rows$pdf %% 1000 == 0, 1000, 0), na.rm = TRUE)
    rows$difference <- rows$pdf - rows$xbrl
    rows$status <- ifelse(is.na(rows$pdf), "only xbrl", ifelse(is.na(rows$xbrl), "only pdf",
                     ifelse(abs(rows$difference) <= room | abs(abs(rows$pdf) - abs(rows$xbrl)) <= room,
                            "agree", "differ")))
    out[[length(out) + 1]] <- cbind(data.frame(cvr = keys$cvr[k], name = pk$name[1],
                                               period_end = keys$period_end[k], basis = keys$basis[k],
                                               stringsAsFactors = FALSE), rows)
  }
  out <- if (length(out)) do.call(rbind, out) else
    data.frame(cvr = character(), name = character(), period_end = as.Date(character()),
               basis = character(), element = character(), label = character(), pdf = numeric(),
               xbrl = numeric(), difference = numeric(), status = character())
  out <- out[c("cvr", "name", "period_end", "basis", "element", "label", "pdf", "xbrl",
               "difference", "status")]
  st <- if (nrow(out)) {
    g <- split(out, paste(out$cvr, out$period_end, out$basis))
    do.call(rbind, lapply(g, function(z) data.frame(
      cvr = z$cvr[1], name = z$name[1], period_end = z$period_end[1], basis = z$basis[1],
      agree = sum(z$status == "agree"), differ = sum(z$status == "differ"),
      only_pdf = sum(z$status == "only pdf"), only_xbrl = sum(z$status == "only xbrl"),
      stringsAsFactors = FALSE)))
  } else data.frame(cvr = character(), name = character(), period_end = as.Date(character()),
                    basis = character(), agree = integer(), differ = integer(),
                    only_pdf = integer(), only_xbrl = integer())
  rownames(st) <- NULL
  rownames(out) <- NULL
  out <- tibble::as_tibble(out)
  attr(out, "status") <- tibble::as_tibble(st)
  out
}

# The lines of a PDF statement with an element: each detail, and each line of
# the statement whose note was set out under it, as the sum of its details.
.pdf_compare_lines <- function(pk) {
  d <- pk[pk$kind == "detail" & !is.na(pk$element), c("element", "label", "value")]
  top <- pk[pk$kind == "detail" & !is.na(pk$line_element) & pk$depth > 0, , drop = FALSE]
  if (nrow(top)) {
    s <- stats::aggregate(value ~ line_element + statement_line, data = top, sum)
    d <- rbind(d, data.frame(element = s$line_element, label = s$statement_line, value = s$value))
  }
  tot <- pk[pk$kind %in% c("total", "closing") & !is.na(pk$element), c("element", "label", "value")]
  d <- rbind(d, tot)
  d[!duplicated(d$element), , drop = FALSE]
}

# Every line of the filing, signed as in xbrl_extract(), whether it is a
# detail or a sum.
.xbrl_all_lines <- function(x, what) {
  if (is.list(x) && !is.data.frame(x) && "facts" %in% names(x)) x <- x$facts
  st <- switch(what, income = "income", balance = "balance", cash_flow = "cashflow")
  src <- rbind(if (all(c("is_total", "balance") %in% names(x)))
                 as.data.frame(x[c("elementid", "is_total", "balance")]),
               as.data.frame(cvrr::cvrr_line[c("elementid", "is_total", "balance")]))
  bal <- src[!is.na(src$elementid) & !is.na(src$balance), ]
  out <- lapply(c("parent", "consolidated"), function(b) {
    l <- tryCatch(suppressWarnings(xbrl_lines(x, st, basis = b)), error = function(e) NULL)
    if (is.null(l) || !nrow(l)) return(NULL)
    l$basis <- b
    l
  })
  l <- do.call(rbind, out[!vapply(out, is.null, NA)])
  if (is.null(l)) return(data.frame(cvr = character(), period_end = as.Date(character()),
                                    basis = character(), elementid = character(), code = character(),
                                    label = character(), signed = numeric(), is_line = logical()))
  debit <- bal$balance[match(l$elementid, bal$elementid)] %in% "debit"
  l$signed <- if (what == "income") ifelse(debit, -1, 1) * l$value else l$value
  l$is_line <- !is.na(l$value)
  l
}

# The filing's figure for an element: its own, or the sum of the lines right
# under it in the taxonomy where it has none.
.xbrl_value_of <- function(e, xk, what) {
  own <- xk$signed[xk$elementid == e & !is.na(xk$signed)]
  if (length(own)) return(own[1])
  codes <- .xbrl_codes_of(e, what)
  if (!length(codes)) return(NA_real_)
  under <- xk[vapply(xk$code, function(cd) any(startsWith(cd, paste0(codes, "."))), NA) &
                !is.na(xk$signed), , drop = FALSE]
  if (!nrow(under)) return(NA_real_)
  under <- under[.xbrl_children_top(under$code), , drop = FALSE]
  sum(under$signed)
}

# The codes of an element in the statement asked for, in any version. The
# table is cut once for each statement and kept.
.xbrl_code_cache <- new.env(parent = emptyenv())
.xbrl_code_table <- function(what) {
  if (is.null(.xbrl_code_cache[[what]])) {
    prefix <- switch(what, income = "^50", balance = "^40", cash_flow = "^60")
    z <- cvrr::cvrr_line[!is.na(cvrr::cvrr_line$elementid) & grepl(prefix, cvrr::cvrr_line$code), c("elementid", "code")]
    z <- unique(z)
    .xbrl_code_cache[[what]] <- split(z$code, z$elementid)
  }
  .xbrl_code_cache[[what]]
}
.xbrl_codes_of <- function(e, what) {
  if (length(e) != 1 || is.na(e)) return(character())
  z <- .xbrl_code_table(what)[[e]]
  if (is.null(z)) character() else z
}
# Is any of codes a under any of codes b?
.xbrl_is_under <- function(a, b) {
  length(a) > 0 && length(b) > 0 && any(outer(a, paste0(b, "."), startsWith))
}

# Elements of the filing that are under any of the elements given, so that
# what the PDF has as one line is not counted again as left out.
.xbrl_under_any <- function(elements, have, what) {
  codes <- unique(unlist(lapply(elements, .xbrl_codes_of, what = what)))
  if (!length(codes)) return(character())
  have <- unique(have[!is.na(have)])
  keep <- vapply(have, function(h) {
    hc <- .xbrl_codes_of(h, what)
    .xbrl_is_under(hc, codes) || .xbrl_is_under(codes, hc)
  }, NA)
  have[keep]
}

# Put the printed and the filed together: the filing's details, each replaced
# by the lines of the PDF that make it where they come to it, and the PDF's
# where there is no filing. Used by pdf_extract(xbrl = ).
.pdf_combine <- function(p, q, what) {
  if (!nrow(q)) {
    p$source <- rep("pdf", nrow(p))
    return(p)
  }
  if (!nrow(p)) {
    q$source <- rep("xbrl", nrow(q))
    return(q)
  }
  key <- function(z) paste(z$cvr, z$period_end, z$basis)
  pk <- key(p)
  qk <- key(q)
  out <- list()
  for (k in union(unique(qk), unique(pk))) {
    P <- p[pk == k, , drop = FALSE]
    Q <- q[qk == k, , drop = FALSE]
    if (!nrow(Q)) {
      P$source <- "pdf"
      out[[length(out) + 1]] <- P
      next
    }
    if (!nrow(P) || !any(P$verified %in% TRUE)) {
      Q$source <- "xbrl"
      out[[length(out) + 1]] <- Q
      next
    }
    pd <- P[P$kind == "detail", , drop = FALSE]
    used <- rep(FALSE, nrow(pd))
    pcodes <- lapply(seq_len(nrow(pd)), function(j)
      c(.xbrl_codes_of(pd$element[j], what), .xbrl_codes_of(pd$line_element[j], what)))
    rows <- list()
    for (i in which(Q$kind == "detail")) {
      e <- Q$element[i]
      codes <- .xbrl_codes_of(e, what)
      fits <- !used & (pd$element %in% e | pd$line_element %in% e |
        vapply(pcodes, .xbrl_is_under, NA, b = codes)) & pd$statement %in% Q$statement[i]
      room <- max(1.01, 0.0005 * abs(Q$value[i]), if (any(pd$value[fits] %% 1000 == 0)) 500 * sum(fits) else 0)
      if (any(fits) && abs(sum(pd$value[fits]) - Q$value[i]) <= room) {
        g <- pd[fits, , drop = FALSE]
        # The filing's line is what the PDF's lines are set out under.
        if (!(nrow(g) == 1 && g$element %in% e)) {
          g$statement_line <- Q$statement_line[i]
          g$detail_1 <- ifelse(is.na(g$detail_1) & g$label != Q$label[i], g$label, g$detail_1)
        }
        # The same line in both, or the PDF's lines under the filing's.
        g$source <- if (nrow(g) == 1 && g$element %in% e) "both" else "pdf"
        g$verified <- TRUE
        used[fits] <- TRUE
        rows[[length(rows) + 1]] <- g
      } else {
        r <- Q[i, , drop = FALSE]
        r$source <- "xbrl"
        rows[[length(rows) + 1]] <- r
      }
    }
    tot <- Q[Q$kind != "detail", , drop = FALSE]
    tot$source <- "xbrl"
    out[[length(out) + 1]] <- .pdf_bind(c(rows, list(tot)))
  }
  .pdf_bind(out)
}

# rbind of frames whose detail columns may differ.
.pdf_bind <- function(frames) {
  frames <- frames[!vapply(frames, is.null, NA)]
  if (!length(frames)) return(NULL)
  cols <- unique(unlist(lapply(frames, names)))
  frames <- lapply(frames, function(f) {
    for (m in setdiff(cols, names(f))) f[[m]] <- NA
    as.data.frame(f)[cols]
  })
  do.call(rbind, frames)
}
