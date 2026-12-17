# Eurostat's accrual-based data (gov_10a_exp): that they're Eurostat's values, with
# only the missing subgroups filled in with 0 as fuggelek.qmd says, and that they add
# up: the subgroups to their main groups, and the main groups to Eurostat's total.
# Eurostat publishes them in million national currency, rounded to 0.1 or (as
# Germany) to 1, so their sums agree within that

testthat::local_edition(3)

# The accrual-based rows of the countries in COFOG (without the sums of its codes that
# stand for Hungarian categories)
accrual_rows <- function() {
  cached("accrual_rows", country_rows()[type == "actual_cofog" & !is.na(cofog)])
}

# For each country, year and main group of the snapshot: its value (`main`), and how
# many subgroups it has (`n`), how many of them are missing (`n_na`), and the sum of
# those that aren't (`sum`)
eurostat_sets <- function() cached("eurostat_sets", {
  es <- eurostat_raw()[cofog != "TOTAL"]
  subs <- es[nchar(cofog) == 6,
             .(n = .N, n_na = sum(is.na(value)), sum = sum(value, na.rm = TRUE)),
             by = .(geo, year, parent = substr(cofog, 1, 4))]
  es[nchar(cofog) == 4, .(geo, year, parent = cofog, main = value)][subs, on = .(geo, year, parent)]
})

test_that("the accrual-based data are Eurostat's, but for the subgroups filled in with 0", {
  es <- eurostat_raw()[cofog != "TOTAL", .(geo, year, cofog, eurostat = value, in_eurostat = TRUE)]
  both <- merge(es, accrual_rows()[, .(geo, year, cofog, value)], by = c("geo", "year", "cofog"),
                all = TRUE)
  expect_identical(both[is.na(in_eurostat), .N], 0L, label = "values that Eurostat doesn't have")
  expect_identical(both[!is.na(eurostat) & is.na(value), .N], 0L,
                   label = "Eurostat's values left out")
  expect_equal(both[!is.na(eurostat), value], both[!is.na(eurostat), eurostat], tolerance = 0)
  # Where Eurostat has no value: left out, or filled in with 0, but only in subgroups
  filled <- both[is.na(eurostat) & !is.na(value)]
  expect_true(all(filled$value == 0))
  expect_true(all(nchar(filled$cofog) == 6))
})

test_that("missing subgroups are 0 exactly where the others add up to their main group", {
  # fuggelek.qmd: where the subgroups that are there add up to their main group
  # anyway, the missing ones are 0, just not published. data_prepare.R takes them to
  # add up within the rounding of the figures, up to 0.5 for each of them and for the
  # main group, as the tests below take the subgroups to add up
  sets <- eurostat_sets()[n_na > 0 & !is.na(main)]
  sets[, `:=`(gap = abs(main - sum), tolerance = rounding_tolerance(n - n_na, 1))]
  sets[, adds_up := gap <= tolerance]
  # And none is near the bound, so that the decision doesn't hinge on the tolerance
  expect_true(all(sets$gap <= sets$tolerance / 2 | sets$gap > 2 * sets$tolerance),
              label = "every set clearly within, or clearly beyond, the rounding")
  es <- eurostat_raw()[cofog != "TOTAL" & nchar(cofog) == 6 & is.na(value),
                       .(geo, year, parent = substr(cofog, 1, 4), cofog)]
  missing <- sets[es, on = .(geo, year, parent), nomatch = 0]
  missing <- accrual_rows()[, .(geo, year, cofog, value)][missing, on = .(geo, year, cofog)]
  expect_true(all(missing[adds_up == TRUE, value] == 0))
  expect_true(all(is.na(missing[adds_up == FALSE, value])))
  expect_gt(missing[adds_up == TRUE, .N], 0)
})

test_that("a main group's subgroups are either all there, or none", {
  # So that the parts of a main group add up to it in the charts: no country reports
  # some of them but not the others (where the others aren't known to be 0)
  structure <- eurostat_raw()[cofog != "TOTAL" & nchar(cofog) == 6,
                              .(n_all = uniqueN(cofog)), by = .(parent = substr(cofog, 1, 4))]
  rows <- accrual_rows()
  mains <- rows[level == "main_group", .(geo, year, parent = cofog)]
  subs <- rows[level == "subgroup", .(n = .N), by = .(geo, year, parent = cofogParent)]
  sets <- subs[mains, on = .(geo, year, parent)][structure, on = .(parent), nomatch = 0]
  expect_true(all(is.na(sets$n) | sets$n == sets$n_all))
  expect_gt(sets[!is.na(n), .N], sets[is.na(n), .N])
})

test_that("the subgroups add up to their main group", {
  rows <- accrual_rows()
  sums <- rows[level == "subgroup", .(n = .N, sum = sum(value)), by = .(geo, year, cofog = cofogParent)]
  checked <- rows[level == "main_group"][sums, on = .(geo, year, cofog)]
  expect_false(anyNA(checked$value))
  expect_true(all(abs(checked$value - checked$sum) <= rounding_tolerance(checked$n, 1)))
})

test_that("the main groups add up to Eurostat's total", {
  rows <- accrual_rows()
  sums <- rows[level == "main_group", .(n = .N, sum = sum(value), total = total[1],
                                        totals = uniqueN(total)), by = .(geo, year)]
  # The total of the data is the sum of the main groups
  expect_true(all(sums$totals == 1))
  expect_equal(sums$total, sums$sum, tolerance = 1e-12)
  # And Eurostat's own total
  eurostat <- eurostat_raw()[cofog == "TOTAL" & !is.na(value), .(geo, year, eurostat = value)]
  checked <- sums[eurostat, on = .(geo, year), nomatch = 0]
  expect_gte(nrow(checked), 0.95 * nrow(sums))
  expect_true(all(abs(checked$sum - checked$eurostat) <= rounding_tolerance(checked$n, 1)))
})

test_that("every country-year has the ten main groups, or no data at all", {
  rows <- accrual_rows()
  mains <- rows[level == "main_group", .(codes = paste(sort(cofog), collapse = " ")), by = .(geo, year)]
  expect_true(all(mains$codes == paste(sprintf("GF%02d", 1:10), collapse = " ")))
  expect_identical(nrow(mains), uniqueN(rows[, .(geo, year)]))
  expect_setequal(unique(rows$geo), member_states())
})

test_that("the accrual-based data are only of the years with Hungarian data", {
  # fuggelek.qmd: the table is filtered to the years with Hungarian data
  years <- unique(raw_data()[type == "actual_cofog", year])
  expect_setequal(years, unique(raw_data()[geo == "HU" & type == "actual_cofog", year]))
  expect_setequal(unique(eurostat_raw()[geo == "HU" & !is.na(value), year]), years)
})
