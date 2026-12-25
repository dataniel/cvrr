# A page made ready: words parted, figures mended, halves told apart.

test_that("a word that holds several is parted, each figure in its column", {
  w <- text_page(list(c("Oms\u00e6tning", "1.200", "1.100"), c("Vareforbrug", "-700", "-600"),
                      c("L\u00f8n", "-250", "-240")))
  # The minus is a hyphen that does not break, and a tab stands between.
  one <- data.frame(width = 530 - 60, height = 9, x = 60, y = 200, space = FALSE,
                    text = "Bruttoresultat\t\u2011867\t\u20111.427")
  got <- .pdf_tabs(rbind(w, one))
  new <- got[got$y == 200, ]
  expect_equal(new$text, c("Bruttoresultat", "-867", "-1.427"))
  expect_equal(new$x + new$width, c(60 + 14 * 4.5, 430, 530))
  # A page without any is as it was.
  expect_identical(.pdf_tabs(w), w)
})

test_that("a figure set in pieces is put together, and two figures are not", {
  w <- data.frame(width = c(10, 20, 30, 5, 30, 30), height = 9, x = c(100, 111, 200, 231, 300, 335),
                  y = 100, space = FALSE, text = c("21", ".801", "109.39", "6", "12.500", "13.400"))
  expect_equal(.pdf_mend_figures(w)$text, c("21.801", "109.396", "12.500", "13.400"))
  # A date and a note's number are left.
  d <- data.frame(width = 10, height = 9, x = c(100, 111, 122), y = 100, space = TRUE, text = c("31.", "12.", "2023"))
  expect_equal(.pdf_mend_figures(d)$text, d$text)
})

test_that("the number of the page is no figure of the table", {
  foot <- function(k) at(c(paste("Fiskehuset A/S - \u00c5rsrapport 2023", k)), y = 800)
  body <- function(k) list(c("Balance"), c("Varer", as.character(100 + 7 * k), "90"), c("Kasse", "20", "10"))
  p <- .pdf_prepare(text_of(c(body(1), list(at(c("Fiskehuset A/S", "", "7"), y = 800))),
                            c(body(2), list(at(c("Fiskehuset A/S", "", "8"), y = 800))),
                            c(body(3), list(at(c("Fiskehuset A/S", "", "9"), y = 800))))$pages[[1]])
  for (k in 1:3) {
    l <- attr(p[[k]], "lines")
    expect_false(any(l$figure[l$text == as.character(6 + k)]))
    expect_equal(sum(l$figure), 4)
  }
  # A figure that does not go up with the pages is one of the table.
  p <- .pdf_prepare(text_of(c(body(1), list(at(c("I alt", "", "7"), y = 800))),
                            c(body(2), list(at(c("I alt", "", "7"), y = 800))))$pages[[1]])
  expect_true(attr(p[[1]], "lines")$figure[attr(p[[1]], "lines")$text == "7"])
})

# Assets to the left, liabilities to the right, on one page.
left_half <- list(c("Aktiver", "2023", "2022"), c("Goodwill", "100", "120"), c("Bygninger", "1.800", "1.900"),
                  c("Inventar", "300", "250"), c("Varelager", "150", "120"), c("Debitorer", "250", "230"),
                  c("Bankindest\u00e5ende", "400", "380"), c("Aktiver i alt", "3.000", "3.000"))
right_half <- list(c("Passiver", "2023", "2022"), c("Selskabskapital", "500", "500"), c("Overf\u00f8rt resultat", "1.200", "700"),
                   c("Egenkapital", "1.700", "1.200"), c("Bankg\u00e6ld", "600", "1.100"), c("Kreditorer", "200", "200"),
                   c("Anden g\u00e6ld", "500", "500"), c("Passiver i alt", "3.000", "3.000"))
side <- function(lines, left, edges, top = 100, step = 15) lapply(seq_along(lines), function(k)
  at(lines[[k]], y = top + step * (k - 1), left = left, edges = edges))

test_that("two tables beside each other are read one after the other", {
  s <- sheets_of(c(side(left_half, 40, c(200, 260)), side(right_half, 310, c(470, 530))))
  expect_length(s, 2)
  expect_equal(attr(s, "of"), c(1L, 1L))
  names_on <- function(s) { L <- .pdf_rows(s); L$label[L$has] }
  first <- function(lines) vapply(lines[-1], `[`, "", 1)
  expect_equal(names_on(s[[1]]), first(left_half))
  expect_equal(names_on(s[[2]]), first(right_half))
  # Lines at heights of their own: text to the left, a table to the right.
  prose <- lapply(1:14, function(k) at(c("Selskabet har i \u00e5ret haft en god drift som ventet"), y = 95 + 11 * k, left = 40))
  s <- sheets_of(c(prose, side(right_half, 310, c(470, 530), top = 103, step = 17)))
  expect_length(s, 2)
  expect_equal(names_on(s[[2]]), first(right_half))
  # The text of the right half may begin a few points before its names.
  over <- side(list("Noter til balancen"), 304, NULL, top = 80)
  s <- sheets_of(c(prose, over, side(right_half, 310, c(470, 530), top = 103, step = 17)))
  expect_length(s, 2)
  expect_equal(.pdf_rows(s[[2]])$words[1], "Noter til balancen")
  expect_equal(names_on(s[[2]]), first(right_half))
})

test_that("a table over the whole page is one table", {
  wide <- lapply(left_half, function(l) c(l, "10", "20"))
  s <- sheets_of(lapply(seq_along(wide), function(k) at(wide[[k]], y = 100 + 15 * k, left = 40, edges = c(300, 370, 450, 530))))
  expect_length(s, 1)
  # Two columns of names, as a key beside the table, with a figure on few lines.
  s <- sheets_of(c(left_half, list(c("Noter", "1", "2"))))
  expect_length(s, 1)
})

test_that("a heading in a margin of its own is not a part of the names", {
  lines <- c(left_half[-1], right_half[-1])
  s <- sheets_of(c(list(at("Balance 31.", y = 100, left = 30), at("decem-", y = 130, left = 30), at("ber", y = 145, left = 30)),
                   side(lines, 200, c(430, 530))))
  L <- .pdf_rows(s[[1]])
  expect_equal(L$label[L$has], vapply(lines, `[`, "", 1))
  # The heading is over the table now, a word set in two lines put together.
  expect_equal(L$words[!L$has], c("Balance 31.", "december"))
})

test_that("what stands on the two halves of a page can be told apart afterwards", {
  r <- data.frame(page = c(1L, 1L, 2L, 2L), statement = "balance", line = c(1L, 2L, 1L, 2L))
  got <- .pdf_apart(r, c(4L, 4L))
  expect_equal(got$line, c(1L, 2L, 1001L, 1002L))
  expect_equal(.pdf_new_table(got$line), c(FALSE, FALSE, TRUE, FALSE))
  # Pages that are one sheet each are left alone, and tables are numbered on.
  expect_identical(.pdf_apart(r, c(4L, 5L)), r)
  t <- data.frame(page = c(1L, 2L, 2L), table = c(1L, 1L, 2L), line = 1L)
  expect_equal(.pdf_apart(t, c(4L, 4L))$table, 1:3)
})
