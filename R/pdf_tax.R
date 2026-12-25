# The tax pages behind internal accounts
#
# Internal accounts often have the accountant's tax pages behind them, and a
# note on the tax may hold one of them:
#
# * the computation of taxable income: the result before tax as in the income
#   statement, what the tax law adds and takes off (permanent differences, as
#   income from subsidiaries that is not taxed and costs that may not be
#   deducted, and temporary ones, as depreciation for tax that is not the
#   depreciation in the accounts), and the taxable income with the tax at the
#   rate;
# * the depreciation for tax: what each pool stood at, what was bought and
#   sold, the basis, and the depreciation at the rate the law gives the pool,
#   25 per cent of plant and machinery and 4 of buildings;
# * the deferred tax: what stands at one value in the accounts and at another
#   for tax, the difference, and the tax of the differences at the rate;
# * the losses carried forward: what there was, what was used, what is left;
# * the owner's tax, behind the accounts of a business that is taxed in its
#   owner: personal and capital income, the labour market contribution, and
#   the taxes to the state and the municipality.
#
# Their lines are named as lines of the accounts, but they are no part of
# them: corrections with the sign the tax law gives them, values for tax that
# are not those in the accounts, or the owner's tax and not the company's.
# Read as a note, a computation made the note not add up and was turned as a
# cost; read as a statement, a tax result that ends in "Resultat" made a second
# report of the same company and year; read as the company's, the owner's tax
# failed against the company's result before tax. So each is read as a table of
# its own, with its kind, and held against the accounts (.pdf_tax_checks).
#
# A table is found by a heading the tax law gives ("Opgørelse af skattepligtig
# indkomst", "Skattemæssige afskrivninger", "Opgørelse af udskudt skat") or,
# with no heading, by a result where the lines under it come to the taxable
# income. Where it ends is told by its sums: the last line that the first adds
# up to, and the tax at the rate after it. Its kind is told by the heading and,
# for the owner's tax, by its lines, whatever the heading: personal income, the
# labour market contribution, the taxes to the state and the municipality.
# Deferred tax is told by its figures as well, where the value in the accounts
# less the value for tax is the difference on every line. A line at a rate of
# the one it is worked out from, 22 per cent of the taxable income or 25 of the
# basis, has the rate beside it.

.PDF_TAX_KINDS <- c("computation", "depreciation", "deferred", "losses", "personal")

# Headings, on a line with no figures, by the kind of table they stand over.
# "Skattepligtig indkomst" with figures is the last line of a computation, and
# alone it is a heading over one. "Skatteberegning" is a heading over the
# owner's tax as often as over the company's: the lines tell which.
.PDF_TAX_TITLES <- c(
  computation = paste0(
    "(opg.relse|beregning|udregning|specifikation) af (den |.rets )?(skattepligtige?|skattem.ssig[et]?) (indkomst|resultat)",
    "|^\\W*([0-9]{1,2}\\W*)?(skattepligtig indkomst|skatteberegning|skatteopg.relse|indkomstopg.relse",
    "|skattem.ssig (indkomst|resultat)?opg.relse|skattem.ssigt? (resultat|indkomst))\\W*$",
    "|(computation|calculation|reconciliation) of (the )?taxable (income|profit)|^\\W*taxable income\\W*$"),
  depreciation = paste0(
    "^\\W*([0-9]{1,2}\\W*)?((opg.relse|beregning|specifikation) af (de )?)?(skattem.ssige? (afskrivning|saldo)",
    "|saldoafskrivning|afskrivningsgrundlag|afskrivningssaldo)|^\\W*(tax depreciation|capital allowances)\\b"),
  deferred = paste0(
    "(opg.relse|beregning|udregning|specifikation) af (den )?(udskudte? skat|midlertidige forskelle)",
    "|^\\W*([0-9]{1,2}\\W*)?midlertidige forskelle\\W*$|(computation|calculation) of deferred tax"),
  losses = paste0(
    "^\\W*([0-9]{1,2}\\W*)?((opg.relse|specifikation) af )?(fremf.rbar[et]?|fremf.rt[e]?|skattem.ssig[et]?) underskud",
    "|underskud til fremf.rsel|^\\W*tax loss(es)? carried forward"),
  personal = paste0(
    "^\\W*(personlig(e)? (skat|indkomst)|personal (tax|income)|slutskat|forskudsopg.relse)\\W*$",
    "|skatteberegning for|^\\W*(virksomhedsordning|kapitalafkastordning)(en)?\\W*$"))
.PDF_TAX_TITLE <- paste(.PDF_TAX_TITLES, collapse = "|")

# The last line of a computation: the taxable income, or the tax result of a
# business that is taxed in its owner.
.PDF_TAX_END <- paste0(
  "^\\W*(.rets |samlet |den )?(skattepligtige? indkomst|skattem.ssig[et]? (resultat|indkomst|overskud|underskud)",
  "|taxable (income|profit))\\b")
.PDF_TAX_TAX <- "skat|tax"
# The first line, said in so many words, and the line of the statement it is.
.PDF_TAX_BEFORE <- paste0(
  "^\\W*(ordin.rt )?(resultat|overskud|underskud|profit|result|income)( ?/ ?\\w+)? f.r (skat|selskabsskat)",
  "|^\\W*(profit|result|income|loss)( ?/ ?\\(?loss\\)?)? before (income )?tax")
# Where a computation with no heading may begin: a result, or the owner's income.
.PDF_TAX_START <- paste0(.PDF_TAX_BEFORE, "|", .PDF_RESULT, "|^\\W*(personlig indkomst|resultat af virksomhed)")
# The owner's tax, in the words of the Danish tax law: none of them is a
# company's.
.PDF_TAX_PERSONAL <- paste0(
  "personlig(e)? indkomst|kapitalindkomst|aktieindkomst|ligningsm.ssige? fradrag|personfradrag",
  "|besk.ftigelsesfradrag|\\bam-?bidrag|arbejdsmarkedsbidrag|\\bbundskat|\\bmellemskat|\\btop-?skat",
  "|\\bkommuneskat|kommunal (indkomst)?skat|\\bkirkeskat|sundhedsbidrag|\\brestskat\\b|overskydende skat",
  "|forel.big(e)? skat|virksomhedsskat|kapitalafkast|opsparet overskud|h.vet overskud",
  "|personal income|labour market contribution")
# The rates a line may be at without saying so. In Denmark the corporate tax
# since 2016, the pool of plant and machinery, the labour market contribution
# and buildings. In Greenland the corporate tax of 25 %, 26.5 % with the
# surcharge of 6 % on what was not paid on account, and plant and machinery
# at 30 % of the pool. In 68 internal reports (dev/pdf_skat_validering.R,
# 2026) the tables that said a rate said 25 %, 26.5 % or 30 %; none was at
# 22 %. Others, as earlier rates, are found where the line or the heading
# says them.
.PDF_TAX_RATES <- c(0.22, 0.25, 0.265, 0.30, 0.08, 0.04)
# The corporate tax of a computation that does not say its rate: 22 % in
# Denmark; in Greenland 25 %, and up to 26.5 % with the surcharge, which is
# only on the part not paid on account.
.PDF_TAX_CORPORATE <- list(denmark = c(0.22, 0.22), greenland = c(0.25, 0.265))
# Only a line that says it is a tax, a depreciation or a contribution is at a
# rate it does not say.
.PDF_TAX_RATED <- "skat|afskriv|bidrag|\\btax|depreciation|allowance"

# The rates said in words: "22 %", "Afskrivning (25 % / 4 %)", "26,5%".
.pdf_rates_said <- function(x) {
  m <- unlist(regmatches(x, gregexpr("[0-9]{1,2}([.,][0-9]{1,2})? ?%", x)))
  r <- suppressWarnings(as.numeric(sub(",", ".", sub(" ?%$", "", m), fixed = TRUE))) / 100
  unique(r[!is.na(r) & r > 0 & r < 1])
}

# The tax tables of page L. Each has its kind, its heading (NA where it has
# none), its rows of figures `i` with the matrix `V` and the reduction `r`, the
# row it comes to (`e`, of `i`), the tax at the rate after that (`tax`), and the
# rows of the page it takes up: `all`, and `core` without the tax at the rate.
.pdf_tax_blocks <- function(L) .pdf_once(L, "tax", .pdf_find_tax_blocks(L))

.pdf_find_tax_blocks <- function(L) {
  if (is.null(L) || !length(L$line)) return(list())
  n <- length(L$line)
  title <- which(!L$has & nchar(L$words) < 80)
  title <- title[.says(.PDF_TAX_TITLE, tolower(L$words[title]))]
  ends <- which(L$has)
  ends <- ends[.says(.PDF_TAX_END, tolower(L$label[ends]))]
  if (!length(title) && !length(ends)) return(list())
  lab <- tolower(L$label)
  # Another note begins with its number, another table with its heading.
  stops <- sort(unique(c(which(!L$has & !is.na(L$number)), title)))
  starts <- if (length(ends)) which(L$has & .says(.PDF_TAX_START, lab)) else integer()
  at <- c(title, starts)
  titled <- c(rep(TRUE, length(title)), rep(FALSE, length(starts)))
  o <- order(at, !titled)
  at <- at[o]
  titled <- titled[o]
  taken <- logical(n)
  out <- list()
  for (k in seq_along(at)) {
    a <- at[k]
    if (taken[a]) next
    later <- stops[stops > a]
    to <- if (length(later)) min(later) - 1L else n
    # With no heading, only where the taxable income stands below.
    if (!titled[k] && !any(ends >= a & ends <= to)) next
    rows <- if (titled[k]) seq_len(n)[seq_len(n) > a & seq_len(n) <= to] else a:to
    b <- .pdf_tax_block(L, rows, if (titled[k]) a else NA_integer_)
    if (is.null(b)) next
    taken[b$all] <- TRUE
    out[[length(out) + 1L]] <- b
  }
  out
}

.pdf_tax_block <- function(L, rows, title) {
  i <- rows[L$has[rows]]
  if (length(i) < 2) return(NULL)
  m <- .pdf_matrix(L, i)
  if (is.null(m) || !ncol(m$V)) return(NULL)
  some <- rowSums(!is.na(m$V)) > 0
  i <- i[some]
  V <- m$V[some, , drop = FALSE]
  n <- length(i)
  if (n < 2) return(NULL)
  label <- L$label[i]
  low <- tolower(label)
  heading <- if (is.na(title)) "" else tolower(L$words[title])
  kind <- if (is.na(title)) "computation" else
    names(.PDF_TAX_TITLES)[vapply(.PDF_TAX_TITLES, .says, NA, text = heading)][1]
  # The value in the accounts, the value for tax, and the difference: the
  # differences add up, and that is deferred tax whatever the heading.
  diff <- NA_integer_
  if (ncol(V) >= 3) {
    x <- V[, 1:3, drop = FALSE]
    full <- rowSums(is.na(x)) == 0 & rowSums(x != 0, na.rm = TRUE) >= 2
    if (any(full) && (all(abs(x[full, 1] - x[full, 2] - x[full, 3]) <= 1) ||
                      all(abs(x[full, 2] - x[full, 1] - x[full, 3]) <= 1))) {
      diff <- 3L
      kind <- "deferred"
    }
  }
  if (any(.says(.PDF_TAX_PERSONAL, tolower(c(L$words[rows], label))))) kind <- "personal"
  W <- if (is.na(diff)) V else V[, diff, drop = FALSE]
  r <- .pdf_reduce(W, ifelse(nzchar(label), label, "i alt"))
  # The last line the first adds up to; with no heading it must be the
  # taxable income in so many words as well.
  reach <- which(r$sum & r$from == 1L)
  told <- which(.says(.PDF_TAX_END, low))
  if (is.na(title)) {
    if (!length(reach) || !.says(.PDF_TAX_END, low[max(reach)])) return(NULL)
    e <- max(reach)
  } else {
    e <- if (length(reach)) max(reach) else if (length(told)) max(told) else
      if (any(r$sum)) max(which(r$sum)) else n
  }

  # The rate of each figure, of the sum it is worked out from: the nearest
  # above, or the line above; after the last line, of that. The taxable income
  # is rounded down to a hundred kroner before the tax is worked out.
  rates <- function(k) unique(c(.pdf_rates_said(c(label[k], heading)),
                                if (.says(.PDF_TAX_RATED, low[k])) .PDF_TAX_RATES))
  rate_of <- function(v, base, rr) {
    if (is.na(v) || is.na(base) || v == 0 || base == 0 || !length(rr)) return(NA_real_)
    room <- pmin(rr * 100 + 1.5, 0.01 * rr * abs(base) + 1)
    hit <- rr[abs(abs(v) - rr * abs(base)) <= room]
    if (length(hit)) hit[1] else NA_real_
  }
  R <- matrix(NA_real_, n, ncol(V))
  for (k in seq_len(n)[-1]) {
    rr <- rates(k)
    if (!length(rr)) next
    sums <- which(r$sum[seq_len(k - 1L)])
    base <- unique(c(if (k > e) e, if (length(sums)) max(sums), k - 1L))
    for (j in seq_len(ncol(V))) for (b in base) {
      R[k, j] <- rate_of(V[k, j], V[b, j], rr)
      if (!is.na(R[k, j])) break
    }
  }
  # A last line that is the tax at the rate of the one above is not the end.
  if (e == n && !(e %in% reach) && any(!is.na(R[n, ])) && kind %in% c("computation", "deferred")) e <- n - 1L

  after <- if (e < n) (e + 1L):n else integer()
  tax <- integer()
  if (kind %in% c("computation", "deferred")) {
    # The tax at the rate, a line or two; or the tax, where it is not at the
    # rate, as when a loss was used. What comes after is another table.
    for (k in after) {
      at_rate <- any(!is.na(R[k, ])) || (grepl("%", low[k]) && .says(.PDF_TAX_TAX, low[k]))
      plain <- !length(tax) && k == e + 1L && .says(.PDF_TAX_TAX, low[k]) &&
        !.says("udskud|deferred|regulering|adjustment|tidligere .r|prior year", low[k])
      if (!at_rate && !plain) break
      tax <- c(tax, k)
      if (length(tax) == 2L) break
    }
    last <- max(c(e, tax))
    core <- e
  } else if (kind == "personal") {
    # The owner's taxes, what was paid and what is owed: all of it.
    tax <- after
    last <- n
    core <- n
  } else {
    # Depreciation and losses go as far as their sums: a pool after a pool.
    last <- max(c(e, which(r$sum)))
    core <- last
  }
  head <- if (is.na(title)) integer() else title
  list(kind = kind, title = title, i = i, V = V, at = m$at, r = r, e = e, tax = tax, last = last,
       rate = R, ok = e %in% reach, all = c(head, i[1]:i[last]), core = c(head, i[1]:i[core]))
}

# Which rows of page L are in a tax table, heading and all; with `tax =
# FALSE`, not the tax at the rate after its last line.
.pdf_tax_inside <- function(L, tax = TRUE, blocks = .pdf_tax_blocks(L)) {
  inside <- logical(length(L$line))
  for (b in blocks) inside[if (tax) b$all else b$core] <- TRUE
  inside
}

# The taxable income is rounded down to a hundred kroner, and some print
# only the rounded figure: an end in kroner, of a hundred, that the lines
# above come to less under a hundred, adds up. In 68 internal reports
# (2026), 7 of 118 computations were under a hundred kroner from their end.
.pdf_tax_rounded <- function(b) {
  if (b$e < 2) return(FALSE)
  run <- seq_len(b$e - 1L)
  run <- run[!b$r$sum[run]]
  ok <- vapply(seq_len(ncol(b$V)), function(j) {
    v <- b$V[b$e, j]
    if (is.na(v) || v == 0) return(NA)
    s <- sum(b$V[run, j], na.rm = TRUE)
    v %% 100 == 0 && sign(s) == sign(v) && abs(s) - abs(v) >= 0 && abs(s) - abs(v) < 100
  }, NA)
  any(ok %in% TRUE) && !any(ok %in% FALSE)
}

# Every tax table on the pages, as printed: the figures are not turned, for
# their sign is the tax law's. `reconciled` says it adds up: from its first
# line, through what is added and taken off, to its last.
.pdf_tax <- function(L, big) {
  out <- NULL
  for (L1 in L) for (b in .pdf_tax_blocks(L1)) {
    keep <- seq_len(b$last)
    i <- b$i[keep]
    V <- b$V[keep, , drop = FALSE]
    label <- L1$label[i]
    top <- if (is.na(b$title)) NULL else b$title
    u <- .pdf_units(list(L = L1, rows = i, at = b$at, top = top), big[L1$doc])
    if (!b$ok && b$kind == "computation" && all(u$unit == 1)) b$ok <- .pdf_tax_rounded(b)
    # The years may be written once at the top of the page, over the notes: the
    # nearest line above of nothing but a year for each column.
    if (all(is.na(.pdf_year(u$header)))) {
      up <- rev(which(seq_along(L1$line) < i[1] & !L1$has))
      yrs <- lapply(L1$words[up], function(w) regmatches(w, gregexpr("20[0-9]{2}", w))[[1]])
      only <- vapply(seq_along(up), function(k) length(yrs[[k]]) == ncol(V) &&
                       !nzchar(trimws(gsub("20[0-9]{2}|note|noter|t?\\.?kr\\.?|dkk|[^[:alnum:]]", " ", tolower(L1$words[up[k]])))), NA)
      if (any(only)) u$header <- yrs[[which(only)[1]]]
    }
    # A table with no heading of its own is under the note it stands in.
    heading <- if (!is.na(b$title)) L1$words[b$title] else {
      over <- which(!L1$has & seq_along(L1$line) < i[1] & grepl("[[:alpha:]]{3}", L1$words))
      if (length(over)) L1$words[max(over)] else NA_character_
    }
    role <- ifelse(b$r$sum[keep], "sum", "line")
    role[1] <- "start"
    role[b$e] <- "end"
    role[b$tax] <- if (b$kind == "personal") ifelse(b$r$sum[b$tax], "sum", "tax") else "tax"
    # The words over each part of it, "Permanente forskelle", "Driftsmidler".
    from <- if (is.na(b$title)) i[1] else b$title
    words <- which(!L1$has & seq_along(L1$line) > from & seq_along(L1$line) < max(i) &
                     grepl("[[:alpha:]]{3}", L1$words))
    section <- vapply(i, function(x) {
      w <- words[words < x]
      if (length(w)) sub("\\W+$", "", L1$words[max(w)]) else NA_character_
    }, "")
    section[role %in% c("start", "end", "tax")] <- NA
    k <- ncol(V)
    d <- data.frame(kind = b$kind, heading = heading, section = rep(section, each = k),
                    line = rep(seq_along(i), each = k), label = rep(label, each = k),
                    role = rep(role, each = k), column = rep(seq_len(k), length(i)),
                    header = rep(u$header, length(i)), year = rep(.pdf_year(u$header), length(i)),
                    unit = rep(u$unit, length(i)), value = as.vector(t(V)) * rep(u$unit, length(i)),
                    rate = as.vector(t(b$rate[keep, , drop = FALSE])), reconciled = b$ok,
                    page = L1$page[1])
    out <- rbind(out, d[!is.na(d$value), , drop = FALSE])
  }
  out
}

.pdf_tax_table <- function(x) {
  out <- x$tax
  if (is.null(out) || !nrow(out))
    return(tibble::tibble(id = integer(), cvr = character(), name = character(),
                          period_start = as.Date(character()), period_end = as.Date(character()),
                          report = integer(), kind = character(), heading = character(),
                          section = character(), line = integer(), label = character(),
                          role = character(), column = integer(), header = character(),
                          year = integer(), value = numeric(), rate = numeric(), unit = numeric(),
                          reconciled = logical(), ocr = logical(), page = integer(),
                          file = character()))
  rownames(out) <- NULL
  tibble::as_tibble(out[c("id", "cvr", "name", "period_start", "period_end", "report", "kind",
                          "heading", "section", "line", "label", "role", "column", "header", "year",
                          "value", "rate", "unit", "reconciled", "ocr", "page", "file")])
}

.PDF_TAX_CHECKS <- c("taxable income adds up", "tax at the rate", "tax depreciation agrees",
                     "depreciation in the computation agrees",
                     "deferred tax as in the balance sheet", "change in deferred tax agrees")

# The checks of a report's tax tables, each against the accounts `a`, in this
# year's column: does the computation of taxable income add up from a line of
# the income statement; is the tax the rate of the taxable income; is the
# depreciation for tax the one in the computation, and that in the accounts
# there the one in the statement; is the deferred tax at the
# rate the one in the balance sheet; and is the deferred tax of the year the
# change in the balance sheet? The owner's tax is in none of them: it is not
# the company's.
.pdf_tax_checks <- function(tax, a, near, kr) {
  ok <- stats::setNames(rep(NA, length(.PDF_TAX_CHECKS)), .PDF_TAX_CHECKS)
  detail <- stats::setNames(rep(NA_character_, length(.PDF_TAX_CHECKS)), .PDF_TAX_CHECKS)
  out <- function() list(ok = ok, detail = detail)
  if (is.null(a) || !nrow(a)) return(out())
  if (is.null(tax)) tax <- .pdf_tax_table(list())
  st <- a[a$part == "statement", , drop = FALSE]
  s <- st[st$statement == "income", , drop = FALSE]
  s1 <- .pdf_first_table(s)
  s1 <- s1[s1$column == min(s$column, Inf), , drop = FALSE]
  notes <- a[a$part == "note", , drop = FALSE]
  # The first table of a kind.
  first <- function(kind) {
    t <- tax[tax$kind %in% kind, , drop = FALSE]
    if (!nrow(t)) return(t)
    t <- t[t$file == t$file[1] & t$page == t$page[1] & t$heading %in% t$heading[1], , drop = FALSE]
    t[order(t$line), , drop = FALSE]
  }

  comp <- first("computation")
  ct <- .pdf_this_year(comp)
  if (nrow(ct)) {
    start <- ct[ct$role == "start", , drop = FALSE]
    end <- ct[ct$role == "end", , drop = FALSE]
    why <- character()
    if (!all(ct$reconciled)) why <- c(why, "it does not add up to the taxable income")
    # It begins at the result before tax in the statement, where it says so;
    # else at another line of the statement, as the operating result.
    if (nrow(start) && nrow(s1)) {
      before <- s1[.says(.PDF_TAX_BEFORE, tolower(s1$label)), , drop = FALSE]
      if (nrow(before) && .says(.PDF_TAX_BEFORE, tolower(start$label[1]))) {
        hit <- any(near(start$value[1], start$unit[1], before$value, before$unit))
      } else hit <- any(near(abs(start$value[1]), start$unit[1], abs(s1$value), s1$unit))
      if (!hit) why <- c(why, if (nrow(before))
        paste(kr(start$value[1]), "to begin with,", kr(before$value[1]), "before tax in the income statement") else
        paste0("it begins with \"", start$label[1], "\", ", kr(start$value[1]), ", which is no line of the income statement"))
    }
    ok["taxable income adds up"] <- !length(why)
    if (length(why)) detail["taxable income adds up"] <- paste(why, collapse = "; ")

    # The rate: the one the tax is at, the one said in its line or the
    # heading, or else the corporate tax of Denmark or Greenland.
    if (nrow(end)) {
      lines <- ct[ct$role == "tax", , drop = FALSE]
      said <- unique(c(lines$rate[!is.na(lines$rate)], .pdf_rates_said(c(lines$label, comp$heading[1]))))
      rates <- if (length(said)) lapply(said, rep, 2L) else .PDF_TAX_CORPORATE
      income <- max(end$value[1], 0)
      # The tax at the rate in the computation, or the tax of the year in a note
      # or the statement: the current tax, which a deferred tax may hide there.
      have <- lines$value
      unit <- lines$unit
      if (!length(have)) {
        x <- rbind(.pdf_this_year(notes), s1)
        low <- tolower(x$label)
        x <- x[.says("skat|tax", low) & !.says(.PDF_TAX_BEFORE, low) & !.says("udskudt|deferred", low), , drop = FALSE]
        have <- x$value
        unit <- x$unit
      }
      if (length(have)) {
        u <- max(end$unit[1], unit)
        # From the lower rate to the higher, with the rounding at either end.
        at <- function(r) {
          room <- r[2] * max(100, u) + u / 2 + 1
          any(abs(have) >= income * r[1] - room & abs(have) <= income * r[2] + room)
        }
        ok["tax at the rate"] <- any(vapply(rates, at, NA))
        if (!ok["tax at the rate"])
          detail["tax at the rate"] <- if (income > 0)
            paste0(kr(end$value[1]), " of taxable income, and the tax is ", kr(abs(have[1])), ": ",
                   format(round(100 * abs(have[1]) / income, 1), decimal.mark = ","), " % of it") else
            paste0("no taxable income, and the tax is ", kr(abs(have[1])))
      }
    }
  }

  # The depreciation for tax is one of the lines of a computation: all of it,
  # each pool, or each table of it. A pool may have a table of its own, and
  # last year's may stand beside this year's: 68 internal reports had 40
  # tables of it, and held against the first table and the first
  # computation alone, 17 of the 20 reports it was asked of said no.
  deps <- tax[tax$kind %in% "depreciation", , drop = FALSE]
  # This year's column of each computation by itself: one with years over it
  # took away one without, and the second run of the internal reports had one
  # yes fewer than the first.
  comps <- tax[tax$kind %in% "computation", , drop = FALSE]
  comps <- do.call(rbind, c(list(comps[0, , drop = FALSE]),
                            lapply(split(comps, paste(comps$file, comps$page, comps$heading), drop = TRUE),
                                   .pdf_this_year)))
  charge_of <- function(dep) {
    hit <- dep[!is.na(dep$rate), , drop = FALSE]
    if (!nrow(hit)) hit <- dep[dep$role == "line" & .says("afskriv|depreciation|allowance", tolower(dep$label)), , drop = FALSE]
    if (!nrow(hit)) return(NULL)
    if (any(!is.na(dep$year))) {
      hit <- .pdf_this_year(hit)
      return(list(total = sum(abs(hit$value)), each = abs(hit$value)))
    }
    # A column for each pool, and one for them all where there is one.
    whole <- dep[dep$line %in% hit$line, , drop = FALSE]
    them_all <- .says("i ?alt|total|samlet", tolower(whole$header))
    list(total = if (any(them_all)) sum(abs(whole$value[them_all])) else sum(abs(hit$value)),
         each = abs(hit$value))
  }
  if (nrow(deps) && nrow(comps)) {
    per <- lapply(split(deps, paste(deps$file, deps$page, deps$heading), drop = TRUE),
                  function(d) charge_of(d[order(d$line), , drop = FALSE]))
    per <- per[!vapply(per, is.null, NA)]
    if (length(per)) {
      room <- max(deps$unit, comps$unit) * 1.5 + 1
      seen <- function(x) any(abs(abs(comps$value) - x) <= room)
      total <- sum(vapply(per, `[[`, 0, "total"))
      # Or the computation takes the depreciation in the accounts back and
      # sets that for tax against it in one line: the difference. 2 of 40
      # tables of it in 68 internal reports (2026) were so.
      book <- .pdf_this_year(a[a$part %in% "statement" & a$statement %in% "income" &
                                 .says("afskriv|nedskriv|depreciation|amorti", tolower(a$label)), , drop = FALSE])
      book <- abs(book$value[!is.na(book$value) & book$value != 0])
      gap <- abs(total - unique(c(book, sum(book))))
      ok["tax depreciation agrees"] <- seen(total) ||
        any(vapply(per, function(p) seen(p$total) || all(vapply(p$each, seen, NA)), NA)) ||
        any(vapply(gap[gap > 2 * room], seen, NA))
      if (!ok["tax depreciation agrees"])
        detail["tax depreciation agrees"] <- paste(kr(total), "of depreciation for tax is not in the computation of taxable income")
    }
  }

  # The depreciation in the accounts, which a computation adds back before it
  # takes off that for tax, is the depreciation of the income statement, its
  # notes or the cash flow: one line of it, or the lines of it together. A
  # computation that adds up may still be of other figures than the accounts
  # it stands behind, as a draft's.
  if (nrow(comps)) {
    low <- tolower(comps$label)
    dep <- comps$role == "line" & .says("afskriv|nedskriv|amorti|depreciation|impairment", low) &
      !.says("skattem|saldo|for tax|tax depreciation|allowance", low)
    said <- dep & .says("regnskabsm|accounting|in the accounts|book", low)
    # Where it does not say so, the one added back is that in the accounts:
    # the one for tax is taken off.
    book <- comps[if (any(said)) said else dep & comps$value > 0, , drop = FALSE]
    acc <- .pdf_this_year(a[a$statement %in% c("income", "cash flow") &
                              .says("afskriv|nedskriv|depreciation|amorti", tolower(a$label)) &
                              !is.na(a$value) & a$value != 0, , drop = FALSE])
    if (nrow(book) && nrow(acc)) {
      in_is <- acc$part %in% "statement" & acc$statement %in% "income"
      cand <- c(abs(acc$value), if (sum(in_is) > 1) sum(abs(acc$value[in_is])))
      u <- c(acc$unit, if (sum(in_is) > 1) max(acc$unit[in_is]))
      have <- c(abs(book$value), if (nrow(book) > 1) sum(abs(book$value)))
      hu <- c(book$unit, if (nrow(book) > 1) max(book$unit))
      ok["depreciation in the computation agrees"] <- any(vapply(seq_along(have), function(k)
        any(near(have[k], hu[k], cand, u)), NA))
      if (!ok["depreciation in the computation agrees"])
        detail["depreciation in the computation agrees"] <- paste(
          kr(sum(abs(book$value))), "of depreciation in the accounts in the computation,",
          kr(abs(acc$value[in_is | !any(in_is)][1])), "in the", if (any(in_is)) "income statement" else "accounts")
    }
  }

  # The deferred tax at the rate is the provision, or the asset, in the
  # balance sheet: by its name there, or in a note to it, or else any line.
  sheet <- a[a$statement %in% c("assets", "liabilities"), , drop = FALSE]
  def <- first("deferred")
  def <- def[def$role == "tax", , drop = FALSE]
  if (nrow(def) && nrow(sheet)) {
    def <- if (any(!is.na(def$year))) def[def$year %in% max(def$year, na.rm = TRUE), , drop = FALSE] else
      def[def$column == max(def$column), , drop = FALSE]
    now <- .pdf_this_year(sheet)
    named <- now[.says("udskud|deferred", tolower(now$label)), , drop = FALSE]
    cand <- if (nrow(named)) named else now[now$part == "statement", , drop = FALSE]
    if (nrow(cand)) {
      ok["deferred tax as in the balance sheet"] <- any(vapply(seq_len(nrow(def)), function(k)
        any(near(abs(def$value[k]), def$unit[k], abs(cand$value), cand$unit)), NA))
      if (!ok["deferred tax as in the balance sheet"])
        detail["deferred tax as in the balance sheet"] <- paste(
          kr(def$value[1]), "of deferred tax at the rate,",
          if (nrow(named)) paste(kr(unique(named$value)), "in the balance sheet") else "no deferred tax in the balance sheet")
    }
  }

  # The deferred tax of the year, in the note on the tax or the statement, is
  # what the provision less the asset moved over the year: in the first table
  # of each side of the balance sheet, and the first column of each year, for
  # the parent's may stand beside the group's. Where a note to it shows how it
  # moved from last year's amount, the tax of the year is one of its lines,
  # and the others went through the equity, came with a merger, or followed a
  # new rate. Over the 149 public reports of dev/pdf_facit.R, 44 of 49 agree;
  # in the five that do not, the filed accounts disagree with themselves too,
  # or a company was bought.
  side <- function(kind) .pdf_first_table(st[st$statement == kind, , drop = FALSE])
  bs <- rbind(side("assets"), side("liabilities"))
  bs <- bs[.says("udskud|deferred", tolower(bs$label)) & !is.na(bs$year), , drop = FALSE]
  if (any(bs$role == "line")) bs <- bs[bs$role == "line", , drop = FALSE]
  bs <- bs[bs$column == stats::ave(bs$column, bs$year, FUN = min), , drop = FALSE]
  yrs <- sort(unique(bs$year), decreasing = TRUE)
  low <- tolower(a$label)
  flow <- a[a$statement %in% "income" & .says("udskud|deferred", low) &
              !.says(paste0("primo|ultimo|hens.t|provision|aktiv|asset|", .PDF_FIRST_DAY, "|", .PDF_LAST_DAY), low), , drop = FALSE]
  # Of the year the balance sheet moved to, where the columns say their year;
  # else the first column of each table.
  if (any(!is.na(flow$year))) flow <- flow[flow$year %in% yrs[1], , drop = FALSE]
  flow <- flow[flow$column == stats::ave(flow$column, paste(flow$file, flow$page, flow$part, flow$note), FUN = min), , drop = FALSE]
  # Only lines with both years.
  key <- paste(bs$statement, bs$label)
  both <- if (length(yrs) >= 2) intersect(key[bs$year == yrs[1]], key[bs$year == yrs[2]]) else character()
  if (length(both) && nrow(flow)) {
    net <- function(y) {
      x <- bs[bs$year == y & key %in% both, , drop = FALSE]
      sum(ifelse(x$statement == "liabilities", 1, -1) * abs(x$value))
    }
    change <- net(yrs[1]) - net(yrs[2])
    room <- max(flow$unit, bs$unit) * 1.5 + 1
    moves <- numeric()
    nb <- a[a$part %in% "note" & a$statement %in% c("assets", "liabilities") & a$year %in% yrs[1] &
              .says("udskud|deferred", tolower(a$explains)), , drop = FALSE]
    for (g in split(nb, paste(nb$file, nb$page, nb$note, nb$column), drop = TRUE)) {
      g <- g[order(g$line), , drop = FALSE]
      k <- seq_len(nrow(g))
      open <- which(g$role == "line" & abs(abs(g$value) - abs(net(yrs[2]))) <= room)[1]
      if (is.na(open)) next
      shut <- c(which(g$role == "sum" & k > open), Inf)[1]
      # A nought says nothing: it would agree with a year of no deferred tax.
      moves <- c(moves, abs(g$value[k > open & k < shut & g$role == "line" & g$value != 0]))
    }
    seen <- function(x) any(abs(abs(flow$value) - x) <= room)
    ok["change in deferred tax agrees"] <- seen(abs(change)) || any(vapply(moves, seen, NA))
    if (!ok["change in deferred tax agrees"])
      detail["change in deferred tax agrees"] <- paste(kr(abs(change)), "change in the balance sheet,",
                                                       kr(abs(flow$value[1])), "in the tax for the year")
  }
  out()
}
