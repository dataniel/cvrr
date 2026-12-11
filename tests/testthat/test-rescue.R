# What is tried before a report is said not to add up.

one <- function(..., drop = character(), env = parent.frame()) {
  dir <- withr::local_tempdir(.local_envir = env)
  f <- file.path(dir, "a.xml")
  write_filing(f, "11111111")
  add_facts(f, ..., drop = drop)
  suppressMessages(read_reports(dir))
}

test_that("lines above a gross figure they do not add up to are set aside", {
  # 1,500 less 900 and 250 is not 800, but everything from the 800 down holds.
  d <- one(list("Revenue", 1500, "y"), list("RawMaterialsAndConsumablesUsed", 900, "y"),
           list("OtherExternalExpenses", 250, "y"), list("OtherOperatingIncome", 17, "y"))
  expect_true(d$checks$income_reconciled)
  expect_equal(sum(d$income_statement$contribution), 430)
  expect_equal(d$income_statement$contribution[d$income_statement$elementid == "Revenue"], 0)
})

test_that("a line reported as nil is not where the statement has got to", {
  d <- one(list("TaxExpenseOnExtraordinaryEvents", 0, "y"))
  expect_true(d$checks$income_reconciled)
})

test_that("of two amounts for a line, the one that fits is read", {
  d <- one(list("ProfitLossFromOrdinaryOperatingActivities", 999, "y"),
           list("ProfitLossFromOrdinaryOperatingActivities", 500, "y"),
           drop = "ProfitLossFromOrdinaryOperatingActivities")
  expect_true(d$checks$income_reconciled)
  cc <- attr(d$facts, "validated")$cascade
  expect_true("the other amount" %in% cc$pass)
})

test_that("a statement that contradicts itself is still said to", {
  d <- one(list("ProfitLossFromOrdinaryActivitiesBeforeTax", 481000, "y"),
           drop = "ProfitLossFromOrdinaryActivitiesBeforeTax")
  expect_false(d$checks$income_reconciled)
  expect_false(d$checks$all_passed)
})

block <- function(open, close, charge, ..., END = as.Date("2023-12-31"),
                  PREV = as.Date("2022-12-31")) {
  acc <- "AccumulatedImpairmentLossesAndDepreciationOfPropertyPlantAndEquipment"
  extra <- list(...)
  el <- c(acc, acc, "DepreciationOfPropertyPlantAndEquipment", names(extra))
  data.frame(
    file = "a.xml", cvr = "1", period_start = PREV + 1, period_end = END,
    prev_end = PREV, elementid = el, value = c(open, close, charge, unlist(extra)),
    instant = c(PREV, END, rep(NA, length(el) - 2)),
    enddate = c(as.Date(NA), as.Date(NA), rep(END, length(el) - 2)),
    dimensions = "fsa:ClassesOfPropertyPlantAndEquipmentDimension",
    explicit_member = "fsa:ShipsMember", unit = "iso4217:DKK", decimals = "0")
}

test_that("a closing balance with the wrong sign is turned, and shown as filed", {
  m <- xbrl_movements(block(3689000, -3991000, 302000))
  expect_true(all(m$reconciled))
  z <- m[m$item == "closing", ]
  expect_equal(c(z$value, z$tagged, z$sign), c(3991000, -3991000, -1))
  # Only where the block then closes.
  m <- xbrl_movements(block(3689000, -3991000, 300000))
  expect_false(any(m$reconciled))
  expect_equal(m$value[m$item == "closing"], -3991000)
})

test_that("a rare movement is used where the block needs it, and only there", {
  imp <- "ImpairmentLossesOfPropertyPlantAndEquipment"
  m <- xbrl_movements(do.call(block, c(list(100000, 170000, 50000), stats::setNames(20000, imp))))
  expect_true(all(m$reconciled))
  expect_equal(m$value[m$item == "charge"], 70000)
  expect_equal(sum(m$item == "charge"), 1)
  # Here the charge includes it already.
  m <- xbrl_movements(do.call(block, c(list(100000, 150000, 50000), stats::setNames(20000, imp))))
  expect_equal(m$value[m$item == "charge"], 50000)
  # One with a row of its own.
  fx <- "IncreaseDecreaseOfImpairmentLossesAndDepreciationOfPropertyPlantAndEquipmentThroughNetExchangeDifferences"
  m <- xbrl_movements(do.call(block, c(list(100000, 145000, 50000), stats::setNames(-5000, fx))))
  expect_equal(m$value[m$item == "adjustments"], -5000)
  expect_equal(m$item, c("opening", "charge", "adjustments", "closing"))
  expect_false(anyNA(m$label))
})

test_that("a note that leaves the ships out says so", {
  x <- tibble::tibble(file = "a", elementid = c("Ships", "LandAndBuildings", "Equity"),
                      value = 5, basis = "parent", is_line = TRUE,
                      instant = as.Date("2023-12-31"), period_end = as.Date("2023-12-31"))
  m <- tibble::tibble(file = "a", class = "LandAndBuildings")
  expect_equal(unname(.missing_classes(x, "a", "parent", m)), "Ships")
  expect_length(.missing_classes(x, character(), "parent", m), 0)
})
