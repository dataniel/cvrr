test_that("portions come back in order, whatever is in them", {
  got <- .run_portions(c(2, 1, 3), function(i) i * 10, function(d, add) d + add,
                       add = 1, label = "x")
  expect_equal(got, list(11, 21, 31))
  # A portion may well have nothing to say.
  expect_equal(.run_portions(c(1, 1), identity, function(d) NULL, label = "x"),
               list(NULL, NULL))
})

test_that("a warning is said once, not once per portion", {
  said <- testthat::capture_warnings(.run_portions(
    rep(1, 4), identity, function(d) { warning("the {same} thing"); d }, label = "x"))
  expect_length(said, 1)
  expect_match(said, "the {same} thing", fixed = TRUE)
})

test_that("a portion says what it does on the bar, and its messages go nowhere", {
  withr::local_options(cli.width = 120)
  # What the bar holds is what it shows; when it is drawn is cli's affair.
  status <- function() cli:::clienv$progress[[.progress$bar]]$status
  seen <- character()
  shown <- testthat::capture_messages(got <- .run_portions(
    rep(1, 2), identity, function(d) {
      message("not to be seen")
      .progress_say(paste("step of", d))
      seen <<- c(seen, status())
      d
    }, label = "x", name = function(i) paste0("file", i, ".pdf")))
  expect_equal(got, list(1, 2))
  expect_false(any(grepl("not to be seen", shown)))
  expect_equal(trimws(seen), c("file1.pdf: step of 1", "file2.pdf: step of 2"))
  # Without a bar, as in another process, nothing is said and nothing breaks.
  expect_null(.progress$bar)
  expect_silent(.progress_say("nothing"))
})

test_that("groups are kept whole", {
  p <- .portions(c("a", "a", "b", "b", "c", "d"), about = 2)
  expect_equal(p, c(1, 1, 2, 2, 3, 3))
  expect_equal(.portions("a", 25), 1)
})

test_that("cores is a whole number, and more than one needs mirai", {
  expect_equal(.check_cores(1), 1L)
  expect_error(.check_cores(0), "whole number")
  expect_error(.check_cores(1.5), "whole number")
  expect_error(.check_cores("all"), "whole number")
  expect_error(read_reports(tempdir(), cores = 0), "cores")
  local_mocked_bindings(requireNamespace = function(...) FALSE, .package = "base")
  expect_error(.check_cores(2), "install.packages")
})

test_that("many portions give what one does", {
  dir <- withr::local_tempdir()
  # A company's two years, between others, and one report that does not add up.
  for (i in 1:6)
    write_filing(file.path(dir, paste0(i, ".xml")), strrep(i, 8), equity = 100 * i,
                 profit = if (i == 4) 9999 else 430)
  write_filing(file.path(dir, "0.xml"), "33333333", 2022)
  whole <- suppressMessages(read_reports(dir))
  local_mocked_bindings(.portions = function(group, about) match(group, unique(group)))
  split <- suppressMessages(read_reports(dir))
  expect_equal(split[names(split)], whole[names(whole)], ignore_attr = TRUE)
  expect_s3_class(split$findings, "cvrr_screen")
  expect_false(is.null(.validated(split$facts)))
  # The same as the steps run on everything at once.
  x <- suppressMessages(read_xbrl(dir))
  v <- suppressMessages(xbrl_validate(x))
  a <- suppressMessages(xbrl_accounts(v))
  expect_equal(whole$checks, a$checks, ignore_attr = TRUE)
  expect_equal(whole$income_statement[names(a$income_statement)],
               a$income_statement, ignore_attr = TRUE)
})

test_that("other processes give the same as this one", {
  skip_on_cran()
  skip_if_not_installed("mirai")
  # They load the installed package, so only there is it this code they run.
  skip_if(system.file("Meta", "package.rds", package = "cvrr") == "")
  dir <- withr::local_tempdir()
  for (i in 1:4) write_filing(file.path(dir, paste0(i, ".xml")), strrep(i, 8))
  one <- suppressMessages(read_reports(dir))
  local_mocked_bindings(.portions = function(group, about) match(group, unique(group)))
  two <- suppressMessages(read_reports(dir, cores = 2))
  expect_equal(two[names(two)], one[names(one)], ignore_attr = TRUE)
  expect_error(
    .run_portions(c(1, 1), identity, function(d) stop("no {good}"),
                  label = "x", cores = 2), "no {good}", fixed = TRUE)
})
