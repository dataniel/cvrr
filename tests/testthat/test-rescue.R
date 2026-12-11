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

test_that("a class the note leaves out is worked out from the rest of the report", {
  # Buildings in the note; ships only in the balance sheet, 500 to 450.
  # Depreciation is 100, of which 30 is the buildings'.
  D <- as.Date("2023-12-31"); P <- D - 365
  dep <- .PANEL_VARS$depreciation$el
  f <- function(el, value, at = NULL, cls = NA) data.frame(
    file = "a.xml", cvr = "1", period_start = P + 1, period_end = D, prev_end = P,
    elementid = el, value = value, instant = if (is.null(at)) as.Date(NA) else at,
    enddate = if (is.null(at)) D else as.Date(NA),
    dimensions = if (is.na(cls)) NA_character_ else "fsa:ClassesOfPropertyPlantAndEquipmentDimension",
    explicit_member = if (is.na(cls)) NA_character_ else paste0("fsa:", cls, "Member"),
    unit = "iso4217:DKK", decimals = "0")
  b <- "LandAndBuildings"
  note <- rbind(
    f("PropertyPlantAndEquipmentGross", 900e3, P, b), f("PropertyPlantAndEquipmentGross", 900e3, D, b),
    f("AccumulatedImpairmentLossesAndDepreciationOfPropertyPlantAndEquipment", 100e3, P, b),
    f("DepreciationOfPropertyPlantAndEquipment", 30e3, NULL, b),
    f("AccumulatedImpairmentLossesAndDepreciationOfPropertyPlantAndEquipment", 130e3, D, b),
    f("PropertyPlantAndEquipment", 770e3, D, b))
  bal <- rbind(f(b, 800e3, P), f(b, 770e3, D), f("Ships", 500e3, P), f("Ships", 450e3, D),
               f("PropertyPlantAndEquipment", 1300e3, P), f("PropertyPlantAndEquipment", 1220e3, D),
               f(dep, 100e3))
  m <- xbrl_movements(rbind(note, bal))
  s <- m[m$class %in% "Ships", ]
  expect_equal(s$value[s$item == "charge"], 70e3)
  expect_equal(s$value[s$item == "net additions"], 20e3)
  expect_equal(s$value[s$item == "opening"], 500e3)
  expect_setequal(s$source, c("balance sheet", "derived: income statement"))
  expect_true(all(is.na(s$tagged)))
  expect_false(anyNA(s$label))
  expect_true(all(m$covers_fixed_assets))
  # As filed, it is short.
  expect_false(any(xbrl_movements(rbind(note, bal), fill = FALSE)$covers_fixed_assets))

  # Not where the ships do not account for the difference.
  off <- bal
  off$value[off$elementid == "PropertyPlantAndEquipment" & off$instant %in% D] <- 1300e3
  m <- xbrl_movements(rbind(note, off))
  expect_false("Ships" %in% m$class)
  expect_false(any(m$covers_fixed_assets))

  # No charge where the note has more depreciation than the income statement.
  less <- bal
  less$value[less$elementid == dep] <- 10e3
  m <- xbrl_movements(rbind(note, less))
  expect_equal(m$item[m$class %in% "Ships"], c("opening", "closing"))

  # A carrying amount with the wrong sign, and a note in thousands.
  n2 <- note
  n2$value[6] <- -770e3
  m <- xbrl_movements(rbind(n2, bal))
  expect_true(all(m$covers_fixed_assets))
  expect_equal(m$value[m$class %in% b & m$layer == "carrying" & m$item == "closing"], 770e3)
  n3 <- note
  n3$value <- n3$value / 1000
  m <- xbrl_movements(rbind(n3, bal[!bal$elementid %in% "Ships", ]) |>
                        (\(z) { z$value[z$elementid == "PropertyPlantAndEquipment" &
                                          is.na(z$explicit_member) & z$instant %in% D] <- 770e3; z })())
  g <- m[m$item == "charge", ]
  expect_equal(c(g$value, g$tagged), c(30e3, 30))
  expect_true(all(m$covers_fixed_assets))
})

test_that("costs only the notes have are used where they are the difference", {
  cost <- .PANEL_VARS$depreciation$el
  g <- data.frame(code = "1", elementid = "GrossResult", value = 100)
  n <- data.frame(code = "9", elementid = c("GrossResult", "EmployeeBenefitsExpense", cost),
                  value = c(100, 60, 10))
  z <- .note_costs(g, n)
  expect_equal(z$elementid, c("GrossResult", "EmployeeBenefitsExpense", cost))
  expect_true(all(startsWith(z$code[-1], "~")))
  expect_null(.note_costs(g, NULL))
  expect_null(.note_costs(g, n[1, ]))
})

test_that("a part larger than its heading is a line of its own", {
  # 800 less staff 300 is 500, and 120 of other external expenses makes 380.
  # External expenses of 50 were above the 800, with the 120 printed beneath.
  d <- one(list("Revenue", 850, "y"), list("ExternalExpenses", 50, "y"),
           list("OtherExternalExpenses", 120, "y"),
           list("ProfitLossFromOrdinaryOperatingActivities", 380, "y"),
           list("ProfitLossFromOrdinaryActivitiesBeforeTax", 360, "y"),
           list("ProfitLoss", 310, "y"),
           drop = c("ProfitLossFromOrdinaryOperatingActivities",
                    "ProfitLossFromOrdinaryActivitiesBeforeTax", "ProfitLoss"))
  expect_true(d$checks$income_reconciled)
})
