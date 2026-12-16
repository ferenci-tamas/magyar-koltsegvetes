# What the data derive from the spending: the shares (prop, propgdp, propParent), the
# price indices and the real values, and the GDP; and the identities that the text of
# kiadas.qmd relies on

testthat::local_edition(3)

# The countries' rows coded in the data's own classification (the Hungarian one for
# the cash-based data, COFOG for the accrual-based), with their code in it (`code`),
# and that of their main group (`parent`)
native_rows <- function() cached("native_rows", {
  rows <- country_rows()[fifelse(type == "actual_cofog", !is.na(cofog), !is.na(huncode))]
  rows[, `:=`(code = fifelse(type == "actual_cofog", cofog, huncode),
              parent = fifelse(type == "actual_cofog", cofogParent, huncodeParent))]
  rows
})

# The budget bill of 2027's forecasts (in its macroeconomic table, which fuggelek.qmd
# links to) of the years after Eurostat's data: the change of consumer prices and of
# the GDP deflator, and the GDP, in million forints
forecasts <- data.table(year = c(2026L, 2027L), hicp = c(1.017, 1.030),
                        gdp_deflator = c(1.040, 1.034), gdp = c(92303000, 97716000))

test_that("the shares are of the total, of the GDP and of the main group", {
  rows <- country_rows()
  expect_equal(rows$prop, rows$value / rows$total * 100, tolerance = 1e-12)
  expect_equal(rows$propgdp, rows$value / rows$gdp * 100, tolerance = 1e-12)
  expect_equal(rows$propParent, rows$value / rows$totalParent * 100, tolerance = 1e-12)
  native <- native_rows()
  mains <- native[code == parent, .(geo, year, type, parent, main = value)]
  checked <- mains[native, on = .(geo, year, type, parent)]
  expect_equal(checked$totalParent, checked$main, tolerance = 0)
})

test_that("the main groups' shares add up to 100%", {
  # As kiadas.qmd says, so that the stacked charts reach 100%, a ratio of the shares to
  # the base year averages 1 weighted by the base year's shares, and their differences
  # add up to 0 (as the waterfall chart's too)
  sums <- native_rows()[level == "main_group", .(sum = sum(prop)), by = .(geo, year, type)]
  expect_equal(sums$sum, rep(100, nrow(sums)), tolerance = 1e-12)
})

test_that("a country's total is the sum of its main groups, 100% of its spending", {
  # In the data's own classification, as `total`; so its share of the GDP is the
  # redistribution rate (see above). It isn't in a main group, so it has no share of one
  totals <- country_rows()[level == "total"]
  sums <- native_rows()[level == "main_group", .(sum = sum(value)), by = .(geo, year, type)]
  checked <- sums[totals, on = .(geo, year, type)]
  expect_identical(nrow(checked), nrow(sums))
  expect_equal(checked$value, checked$sum, tolerance = 1e-12)
  expect_identical(checked$value, checked$total)
  expect_equal(checked$prop, rep(100, nrow(checked)), tolerance = 1e-12)
  expect_true(all(is.na(checked$totalParent)) && all(is.na(checked$propParent)))
})

test_that("the subgroups' shares of their main group add up to 100%", {
  # Within the rounding of the published figures: to 0.1 million forints in the
  # budgets, to 1 million at most in Eurostat's data
  subs <- native_rows()[level == "subgroup",
                        .(n = .N, sum = sum(propParent), main = totalParent[1]),
                        by = .(geo, year, type, parent)]
  unit <- fifelse(subs$type == "actual_cofog", 1, 0.1)
  expect_true(all(abs(subs$sum - 100) <= 100 * rounding_tolerance(subs$n, unit) / abs(subs$main)))
})

test_that("the main groups' shares of the GDP add up to the redistribution rate", {
  # As kiadas.qmd says: the stacked shares of the GDP reach the total's. (That a share
  # of the GDP is the share of the total times the total's share of the GDP, as it also
  # says, follows from how they're defined, which the test of the shares above checks)
  sums <- native_rows()[level == "main_group",
                        .(sum = sum(propgdp), rate = total[1] / gdp[1] * 100),
                        by = .(geo, year, type)]
  expect_equal(sums$sum, sums$rate, tolerance = 1e-12)
})

test_that("in the cash-based data, the COFOG main groups make up all but F16", {
  # F16 (the items of no function) has no COFOG equivalent; all the other main groups
  # are in COFOG's ten, paired directly or summed (see aggregates.R)
  hu <- raw_data()[geo == "HU" & type != "actual_cofog"]
  mains <- hu[!is.na(cofog) & nchar(cofog) == 4,
              .(n = .N, sum = sum(value), total = total[1]), by = .(year, type)]
  f16 <- hu[huncode == "F16", .(year, type, f16 = value)]
  checked <- f16[mains, on = .(year, type)]
  expect_true(all(checked$n == 10))
  expect_equal(checked$sum, checked$total - checked$f16, tolerance = 1e-12)
})

test_that("in the accrual-based data, the Hungarian main groups make up all but GF04 and GF0108", {
  # Only F09-F13 together are equivalent to GF04 (none of them alone), and the
  # transfers between the levels of government (GF0108) have no Hungarian equivalent.
  # Where the subgroups are published, as F01 and F15 are made of them; within their
  # rounding, as they add up to GF01 only within that
  acc <- country_rows()[type == "actual_cofog"]
  mains <- acc[!is.na(huncode) & nchar(huncode) == 3, .(n = .N, sum = sum(value)), by = .(geo, year)]
  rest <- acc[cofog %in% c("GF04", "GF0108"), .(k = .N, rest = sum(value), total = total[1]),
              by = .(geo, year)]
  checked <- mains[rest[k == 2], on = .(geo, year), nomatch = 0]
  expect_gt(nrow(checked), 0.8 * uniqueN(acc[, .(geo, year)]))
  expect_true(all(checked$n == 10))
  expect_true(all(abs(checked$sum - (checked$total - checked$rest)) <= rounding_tolerance(8, 1)))
})

test_that("the total spending is a plausible share of the GDP", {
  # The general government spends about a fifth to three fifths of the GDP in the EU
  # (Ireland, with its inflated GDP, the least): far from a factor of 1000 off, as a mix-up of
  # millions and billions would make it
  rates <- unique(country_rows()[, .(geo, year, type, rate = total / gdp)])
  expect_true(all(rates$rate > 0.15 & rates$rate < 0.75),
              label = paste(range(rates$rate), collapse = " to "))
})

test_that("Hungary's cash-based and accrual-based total spending are close", {
  # Not the same (they're of different methods, and of a slightly different general
  # government: see adatforras.qmd), but within a fifth or so
  hu <- unique(raw_data()[geo == "HU" & type %in% c("actual", "actual_cofog"), .(year, type, total)])
  both <- dcast(hu, year ~ type, value.var = "total")[!is.na(actual) & !is.na(actual_cofog)]
  expect_gte(nrow(both), 20)
  ratio <- both$actual / both$actual_cofog
  expect_true(all(ratio > 0.8 & ratio < 1.25), label = paste(round(range(ratio), 3), collapse = " to "))
})

test_that("the price indices are Eurostat's, rebased to the year of the real values", {
  base <- deflator_base_year()
  expect_length(base, 1)
  rows <- unique(country_rows()[, .(geo, year, deflatorHICP, deflatorGDP, deflatorP3S13)])
  indices <- list(
    deflatorHICP = snapshot("InflData")[unit == "INX_A_AVG" & coicop == "CP00", .(geo, time, values)],
    deflatorGDP = snapshot("NAMA10Data")[unit == "PD15_NAC" & na_item == "B1GQ", .(geo, time, values)],
    deflatorP3S13 = snapshot("NAMA10Data")[unit == "PD15_NAC" & na_item == "P3_S13", .(geo, time, values)]
  )
  for (column in names(indices)) {
    index <- indices[[column]][!is.na(values), .(geo, year = as.integer(year(time)), index = values)]
    index[, rebased := index / index[match(base, year)], by = geo]
    checked <- index[rows, on = .(geo, year), nomatch = 0]
    expect_gt(nrow(checked), 0)
    expect_equal(checked[[column]], checked$rebased, tolerance = 1e-12, label = column)
    # And nothing where Eurostat has no index, but Hungary's forecasts
    missing <- rows[!index, on = .(geo, year)]
    expect_true(all(is.na(missing[!(geo == "HU" & year %in% forecasts$year), get(column)])),
                label = paste(column, "without Eurostat's index"))
  }
  # In the base year, the real values are the values themselves
  in_base <- country_rows()[year == base & geo == "HU"]
  expect_equal(in_base$valuedeflGDP, in_base$value, tolerance = 1e-12)
})

test_that("Hungary's price indices and GDP after Eurostat's data are the budget's forecasts", {
  hu <- unique(raw_data()[geo == "HU", .(year, deflatorHICP, deflatorGDP, deflatorP3S13, gdp, gdpEUR)])
  setkey(hu, year)
  infl <- snapshot("InflData")[geo == "HU" & coicop == "CP00" & !is.na(values)]
  nama <- snapshot("NAMA10Data")[geo == "HU" & na_item == "B1GQ" & !is.na(values)]
  hicp_years <- infl[, as.integer(year(time))]
  deflator_years <- nama[unit == "PD15_NAC", as.integer(year(time))]
  gdp_years <- nama[unit == "CP_MNAC", as.integer(year(time))]
  # The years after Eurostat's data are those the budget bill forecasts
  expect_true(all(setdiff(hu$year, gdp_years) %in% forecasts$year))
  expect_true(all(hu$year[hu$year > max(hicp_years)] %in% forecasts$year))
  expect_true(all(hu$year[hu$year > max(deflator_years)] %in% forecasts$year))
  for (y in forecasts$year[forecasts$year %in% hu$year]) {
    f <- forecasts[year == y]
    if (!y %in% hicp_years) {
      expect_equal(hu[.(y), deflatorHICP] / hu[.(y - 1L), deflatorHICP], f$hicp, tolerance = 1e-12)
    }
    if (!y %in% deflator_years) {
      expect_equal(hu[.(y), deflatorGDP] / hu[.(y - 1L), deflatorGDP], f$gdp_deflator,
                   tolerance = 1e-12)
      # The budget doesn't forecast the deflator of the government's consumption
      expect_true(is.na(hu[.(y), deflatorP3S13]))
    }
    if (!y %in% gdp_years) {
      expect_identical(hu[.(y), gdp], f$gdp)
      expect_true(is.na(hu[.(y), gdpEUR]))
    }
  }
})

test_that("the GDP is Eurostat's, in national currency and in euros", {
  nama <- snapshot("NAMA10Data")[na_item == "B1GQ" & !is.na(values),
                                 .(geo, year = as.integer(year(time)), unit, values)]
  rows <- unique(country_rows()[, .(geo, year, gdp, gdpEUR)])
  expect_false(anyNA(rows$gdp))
  national <- nama[unit == "CP_MNAC"][rows, on = .(geo, year), nomatch = 0]
  expect_equal(national$gdp, national$values, tolerance = 0)
  euros <- nama[unit == "CP_MEUR"][rows, on = .(geo, year)]
  expect_equal(euros$gdpEUR, euros$values, tolerance = 0)
})

test_that("the real values are the values divided by their price index", {
  rows <- country_rows()
  expect_equal(rows$valuedeflGDP, rows$value / rows$deflatorGDP, tolerance = 1e-12)
  expect_equal(rows$valuedeflHICP, rows$value / rows$deflatorHICP, tolerance = 1e-12)
  expect_equal(rows$valuedeflP3S13, rows$value / rows$deflatorP3S13, tolerance = 1e-12)
  # Hungary's for every year, but before Eurostat's consumer prices (1995), and the
  # government's consumption after its data (the years of the forecasts)
  hu <- rows[geo == "HU"]
  expect_false(anyNA(hu$valuedeflGDP))
  hicp_years <- snapshot("InflData")[geo == "HU" & !is.na(values), as.integer(year(time))]
  expect_identical(sort(unique(hu[is.na(valuedeflHICP), year])),
                   sort(setdiff(unique(hu$year), c(hicp_years, forecasts$year))))
  expect_true(all(hu[is.na(valuedeflP3S13), year] %in% forecasts$year))
})
