test_that("the reports stand side by side with the same line on the same row", {
  skip_if_not_installed("openxlsx2")
  a <- levels_accounts()
  f <- file.path(withr::local_tempdir(), "regnskaber.xlsx")
  pdf_write(a, f)
  s <- openxlsx2::read_xlsx(f, "Side by side", col_names = FALSE, skip_empty_rows = FALSE, skip_empty_cols = FALSE)
  expect_equal(ncol(s), 4L)
  expect_equal(unlist(s[1, -1], use.names = FALSE), c("Alfa Montage A/S", "Beta Byg ApS", "Gamma Service ApS"))
  expect_equal(unlist(s[3, -1], use.names = FALSE), rep("2024-12-31", 3))
  row <- function(name) suppressWarnings(as.numeric(unlist(s[which(trimws(s[[1]]) == name)[1], -1], use.names = FALSE)))
  # In the statement, in a note, and in a note to a note.
  expect_equal(row("Personaleomkostninger"), rep(-3000000, 3))
  expect_equal(row("Nettoomsætning"), rep(10000000, 3))
  expect_equal(row("Bruttofortjeneste"), rep(4800000, 3))
  # The results are of the plan and not of any report: the three print other
  # results on the way, or none.
  expect_equal(row("Resultat før finansielle poster"), rep(1500000, 3))
  expect_equal(row("Resultat før skat"), rep(1400000, 3))
  expect_equal(row("Årets resultat"), rep(1092000, 3))
  expect_equal(row("Aktiver i alt"), rep(3892000, 3))
  expect_equal(row("Passiver i alt"), rep(3892000, 3))
  # A line the act has not is with the others of its group.
  expect_equal(row("Øvrige linjer"), rep(900000, 3))
  title <- which(s[[1]] == "Resultatopgørelse")
  expect_equal(unlist(s[title, -1], use.names = FALSE), rep("adds up", 3))

  d <- openxlsx2::read_xlsx(f, "Details")
  expect_true(all(c("level_1", "level_2", "level_3", "placed", "statement_line") %in% names(d)))
  staff <- d[d$level_2 %in% "Personaleomkostninger", ]
  expect_equal(nrow(staff), 9)
  expect_setequal(d$statement, c("income", "assets", "liabilities"))
})

test_that("a statement that does not add up says so beside the others", {
  skip_if_not_installed("openxlsx2")
  a <- levels_accounts()
  # A cost read wrong in one of them.
  i <- which(a$accounts$label == "Lokaler" & a$accounts$year == 2024 & grepl("alfa", a$accounts$file))
  a$accounts$value[i] <- -900000
  d <- suppressWarnings(pdf_detail(a))
  expect_equal(d$status$adds_up[order(d$status$name)], c(FALSE, TRUE, TRUE))
  f <- file.path(withr::local_tempdir(), "regnskaber.xlsx")
  suppressWarnings(pdf_write(a, f))
  s <- openxlsx2::read_xlsx(f, "Side by side", col_names = FALSE, skip_empty_rows = FALSE, skip_empty_cols = FALSE)
  expect_equal(unlist(s[which(s[[1]] == "Resultatopgørelse"), -1], use.names = FALSE), c("does not add up", "adds up", "adds up"))
})
