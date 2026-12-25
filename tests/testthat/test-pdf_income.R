# What a line is the sum of, tried one length at a time: slow and plain, to hold
# the fast one against.
adds_plainly <- function(z, v, exact, room, named) {
  zero <- all(v == 0)
  for (r in if (zero) list(exact) else list(exact, room)) for (m in seq_len(nrow(z))) {
    y <- z[seq_len(m), , drop = FALSE]
    live <- rowSums(y != 0) > 0
    if (sum(live) < 1 || (zero && sum(live) < 2)) next
    # Alone it may be the sum where it is the same, with nothing between them.
    twin <- live[m] && sum(live) == 1L && all(y[m, ] == v)
    if (sum(live) == 1L && !named && !twin) next
    # The furthest line first.
    y <- y[rev(which(live)), , drop = FALSE]
    n <- nrow(y)
    near <- function(s) all(abs(colSums(y * s) - v) <= r)
    try <- list(rep(1, n))
    if (named) try <- c(try, list(c(1, rep(-1, n - 1L))), list(rep(-1, n)))
    if (named && n >= 2 && n <= 8 && ncol(y) >= 2 && max(abs(v)) >= 500)
      try <- c(try, lapply(seq_len(2^n), function(i) 1 - 2 * (bitwAnd(i - 1L, 2^(seq_len(n) - 1L)) > 0)))
    for (s in try) if (near(s)) {
      out <- rep(1, m)
      out[rev(live)] <- s
      return(out)
    }
  }
  NULL
}

test_that("all lengths tried at once give what one at a time does", {
  set.seed(4)
  found <- 0L
  other <- integer()
  for (k in 1:1500) {
    p <- sample(1:9, 1)
    cols <- sample(1:3, 1)
    z <- matrix(sample(c(0, 0, 1:6 * 300, -(1:6) * 300), p * cols, TRUE), p, cols)
    # Half of them a sum of some of the lines, a few kroner off at times.
    v <- if (k %% 2) colSums(z[seq_len(sample(p, 1)), , drop = FALSE]) + sample(c(0, 0, 1, 3), 1)
         else sample(-8:8 * 300, cols, TRUE)
    named <- k %% 3 == 0
    a <- .pdf_adds(z, v, rep(.01, cols), rep(2, cols), named)
    b <- adds_plainly(z, v, rep(.01, cols), rep(2, cols), named)
    found <- found + !is.null(b)
    if (!identical(as.numeric(a), as.numeric(b))) other <- c(other, k)
  }
  expect_equal(other, integer())
  expect_gt(found, 300)
})

test_that("a page is read the same with and without what is kept on it", {
  w <- data.frame(
    text = c("Resultatopg\u00f8relse", "2023", "2022", "Salg", "1.000", "900", "L\u00f8n", "-600", "-500",
             "\u00c5rets", "resultat", "400", "400"),
    x = c(60, 400, 500, 60, 400, 500, 60, 400, 500, 60, 90, 400, 500),
    y = c(50, 70, 70, 90, 90, 90, 110, 110, 110, 130, 130, 130, 130),
    width = 30, height = 10, space = FALSE)
  w$space[10] <- TRUE
  ready <- .pdf_prepare(list(w))[[1]]
  expect_identical(.pdf_lines(ready), .pdf_lines(w))
  expect_identical(.pdf_text(ready), .pdf_text(w))
  expect_identical(.pdf_page_words(ready), .pdf_page_words(w))
  expect_equal(.pdf_page_words(ready), tolower(paste(w$text, collapse = " ")))
  one <- .pdf_statement(.pdf_rows(ready, 3L), "income")
  two <- .pdf_statement(.pdf_rows(w, 3L), "income")
  expect_false(is.null(one))
  one$memo <- two$memo <- NULL
  expect_equal(one, two)
  # The same page may stand at another place in another document.
  expect_equal(unique(.pdf_rows(ready, 3L)$page), 3L)
  expect_equal(unique(.pdf_rows(ready, 7L)$page), 7L)
})
