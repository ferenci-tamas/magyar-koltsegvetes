# The averages of the groups of countries (EU27, EU15, EU11 and V4): that they're
# the ratios of their members' sums in euros, as if the group were a single country
# (fuggelek.qmd), that their shares add up, and that the EU27's agree with Eurostat's
# own (online)

testthat::local_edition(3)

# The members' accrual-based rows in COFOG, and their totals (which have no code), with
# the rate (`eur`) that converts their national currency to euros: the ratio of their
# GDP in euros and in national currency
members_rows <- function() cached("members_rows", {
  rows <- country_rows()[type == "actual_cofog" & (!is.na(cofog) | level == "total")]
  rows[, eur := gdpEUR / gdp]
  rows
})

# The averages computed anew from the members' rows: for each group, year and
# category (by its code, NA for the total), the members' spending summed in euros, over
# their total spending, their GDP, and their main group's spending, summed in euros;
# with how many members have data (`members`)
group_averages <- function() cached("group_averages", {
  rows <- members_rows()
  rbindlist(lapply(group_codes(), \(g) {
    rows[geo %in% country_groups()[[g]], .(
      members = .N,
      prop = sum(value * eur) / sum(total * eur) * 100,
      propgdp = sum(value * eur) / sum(gdpEUR) * 100,
      propParent = sum(value * eur) / sum(totalParent * eur) * 100
    ), by = .(year, cofog)][, geo := g]
  }))
})

test_that("every member state has its GDP in euros, as the averages need it", {
  expect_false(anyNA(members_rows()$eur))
  expect_true(all(members_rows()$eur > 0))
})

test_that("the groups' averages are the sums in euros of their members with data, as of one country", {
  # fuggelek.qmd: the averages are of the countries with data, whichever they are, so a
  # group may average fewer countries in some years (as without Slovakia before 2010)
  expected <- group_averages()
  got <- raw_data()[geo %in% group_codes(), .(geo, year, cofog, prop, propgdp, propParent)]
  both <- merge(expected, got, by = c("geo", "year", "cofog"), all = TRUE,
                suffixes = c("_expected", ""))
  expect_identical(both[is.na(members), .N], 0L, label = "averages without the members' data")
  expect_identical(both[is.na(prop), .N], 0L, label = "members' data without an average")
  expect_equal(both$prop, both$prop_expected, tolerance = 1e-10)
  expect_equal(both$propgdp, both$propgdp_expected, tolerance = 1e-10)
  expect_equal(both$propParent, both$propParent_expected, tolerance = 1e-10)
  # Which include such averages of fewer countries, so that they're checked too
  expect_true(any(expected$members < lengths(country_groups())[expected$geo]),
              label = "some averages of fewer members than their group has")
})

test_that("the groups' main groups' shares add up to 100%, and their subgroups' nearly", {
  groups <- raw_data()[geo %in% group_codes()]
  sums <- groups[level == "main_group", .(sum = sum(prop)), by = .(geo, year)]
  expect_equal(sums$sum, rep(100, nrow(sums)), tolerance = 1e-12)
  # The subgroups' shares of their main group add up to 100% only within the members'
  # rounding, as their subgroups add up to their main groups within that: by at most
  # the members' tolerances in euros, relative to their main groups in euros
  rows <- members_rows()
  bounds <- rbindlist(lapply(group_codes(), \(g) {
    m <- rows[geo %in% country_groups()[[g]]]
    n <- m[level == "subgroup", .(n = .N), by = .(geo, year, cofog = cofogParent)]
    m[level == "main_group"][n, on = .(geo, year, cofog)][
      , .(bound = 100 * sum(rounding_tolerance(n, 1) * eur) / sum(abs(value) * eur)),
      by = .(year, cofogParent = cofog)][, geo := g]
  }))
  subs <- groups[level == "subgroup", .(sum = sum(propParent)), by = .(geo, year, cofogParent)]
  checked <- bounds[subs, on = .(geo, year, cofogParent)]
  expect_false(anyNA(checked$bound))
  expect_true(all(abs(checked$sum - 100) <= checked$bound))
})

test_that("the EU27's averages agree with Eurostat's own", {
  skip_without_eurostat()
  published <- tryCatch(
    suppressMessages(eurostat::get_eurostat(
      "gov_10a_exp", filters = list(freq = "A", unit = c("PC_GDP", "PC_TOT"), sector = "S13",
                                    na_item = "TE", geo = "EU27_2020"),
      cache = FALSE
    )),
    error = \(e) skip(paste("Eurostat's API failed:", conditionMessage(e)))
  )
  published <- as.data.table(published)[!is.na(values), .(
    cofog = cofog99, year = as.integer(year(time)), unit, published = values
  )]
  # Each category, and the total, which is Eurostat's TOTAL
  ours <- melt(raw_data()[geo == "EU27", .(cofog = fifelse(level == "total", "TOTAL", cofog), year,
                                           PC_GDP = propgdp, PC_TOT = prop)],
               id.vars = c("cofog", "year"), variable.name = "unit", value.name = "ours",
               variable.factor = FALSE)
  checked <- ours[published, on = .(cofog, year, unit), nomatch = 0]
  expect_gt(nrow(checked), 1000)
  expect_gt(checked[cofog == "TOTAL" & unit == "PC_GDP", .N], 10)
  # Eurostat publishes them rounded to 0.1 (percentage points), from unrounded
  # national data, so ours are within half of that, give or take the rounding of the
  # national data. (If Eurostat has revised the national data since the snapshot, this
  # fails until data_prepare.R is run again)
  expect_true(all(abs(checked$ours - checked$published) <= 0.051),
              label = "every average within Eurostat's rounding")
  # And the main groups add up to Eurostat's total, as a share of the GDP
  totals <- raw_data()[geo == "EU27" & level == "main_group", .(ours = sum(propgdp)), by = year][
    published[cofog == "TOTAL" & unit == "PC_GDP"], on = .(year), nomatch = 0]
  expect_gt(nrow(totals), 10)
  expect_true(all(abs(totals$ours - totals$published) <= 0.051))
})
