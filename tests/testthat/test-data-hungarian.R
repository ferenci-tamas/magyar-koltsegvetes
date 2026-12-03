# The cash-based data of the Hungarian budgets: that they're the values of the
# documents that the rule of fuggelek.qmd chooses, and that they add up: the
# subgroups to their main groups, the main groups to the official subtotals of the
# functions, and to the official totals

testthat::local_edition(3)

# The cash-based rows of the Hungarian classification (without the sums of its codes
# that stand for COFOG categories)
cash_rows <- function() {
  cached("cash_rows", raw_data()[geo == "HU" & type != "actual_cofog" & !is.na(huncode)])
}

# The main groups of each function of the Hungarian classification (I. to V.), by the
# name of the function's row in the documents
functions <- list(
  "ÁLLAMI MŰKÖDÉSI FUNKCIÓK" = sprintf("F%02d", 1:3),
  "JÓLÉTI FUNKCIÓK" = sprintf("F%02d", 4:8),
  "GAZDASÁGI FUNKCIÓK" = sprintf("F%02d", 9:14),
  "ÁLLAMADÓSSÁG-KEZELÉS" = "F15",
  "FUNKCIÓBA NEM SOROLHATÓ TÉTELEK" = "F16"
)

# The official totals of the documents: their rows of the total spending (in some
# years consolidated, as the tables are)
official_totals <- function() cached("official_totals", {
  snapshot("HunData")[level == "total" &
                        grepl("^(Konszolidált k|K)iadások összesen$", hunname),
                      .(doc_type, doc_year, year = as.integer(year), type, official = value)]
})

test_that("the source has a single value for each code, year and type of each document", {
  hun <- snapshot("HunData")[!is.na(huncode)]
  expect_identical(anyDuplicated(hun, by = c("doc_type", "doc_year", "year", "type", "huncode")),
                   0L)
  expect_true(all(hun$level %in% c("main_group", "subgroup")))
  expect_true(all(hun[level == "main_group", huncode] %in% sprintf("F%02d", 1:16)))
})

test_that("the source's main groups add up to its subtotals of the functions", {
  hun <- snapshot("HunData")
  expect_setequal(unique(hun[level == "function", hunname]), names(functions))
  rows <- hun[level == "function", .(doc_type, doc_year, column, fun = hunname, official = value)]
  sums <- rbindlist(lapply(names(functions), \(f) {
    hun[level == "main_group" & huncode %in% functions[[f]],
        .(fun = f, sum = sum(value), n = .N), by = .(doc_type, doc_year, column)]
  }))
  checked <- rows[sums, on = .(doc_type, doc_year, column, fun), nomatch = 0]
  # Every subtotal is checked, with all its main groups
  expect_identical(nrow(checked), nrow(rows))
  expect_true(all(checked$n == lengths(functions)[checked$fun]))
  expect_true(all(abs(checked$official - checked$sum) <= rounding_tolerance(checked$n, 0.1)),
              label = "every subtotal within the rounding of the main groups")
})

test_that("the cash-based data are the values of the documents the rule chooses", {
  expected <- hungarian_expected()
  got <- cash_rows()[, .(year, type, huncode, level, value)]
  both <- merge(expected, got, by = c("year", "type", "huncode"), all = TRUE,
                suffixes = c("_source", ""))
  # Every year, type and code of the rule, and nothing else
  expect_identical(both[is.na(value), .N], 0L, label = "rows of the rule missing from the data")
  expect_identical(both[is.na(doc_type), .N], 0L, label = "rows of the data not of the rule")
  expect_identical(both$level, both$level_source)
  # Their values, as in the documents, where these have one (fuggelek.qmd takes a
  # missing value as 0)
  expect_equal(both$value, fcoalesce(both$source_value, 0), tolerance = 0)
})

test_that("only F01.e is missing from the documents (taken as 0)", {
  missing <- hungarian_expected()[is.na(source_value)]
  expect_identical(unique(missing$huncode), "F01.e")
  expect_true(all(cash_rows()[huncode == "F01.e"][missing, on = .(year, type), value] == 0))
})

test_that("every year and type has the 16 main groups and all their subgroups", {
  # All the subgroups of the documents, even in the years whose document has no row of
  # one (as of F01.e: see above)
  subgroups <- sort(unique(snapshot("HunData")[level == "subgroup", huncode]))
  codes <- cash_rows()[, .(mains = paste(sort(huncode[level == "main_group"]), collapse = " "),
                           subs = paste(sort(huncode[level == "subgroup"]), collapse = " ")),
                       by = .(year, type)]
  expect_true(all(codes$mains == paste(sprintf("F%02d", 1:16), collapse = " ")))
  expect_true(all(codes$subs == paste(subgroups, collapse = " ")))
})

test_that("the subgroups add up to their main group", {
  cash <- cash_rows()
  sums <- cash[level == "subgroup", .(n = .N, sum = sum(value)),
               by = .(year, type, huncode = huncodeParent)]
  checked <- cash[level == "main_group"][sums, on = .(year, type, huncode)]
  expect_identical(nrow(checked), nrow(sums))
  expect_true(all(abs(checked$value - checked$sum) <= rounding_tolerance(checked$n, 0.1)))
})

test_that("the total is the sum of the main groups", {
  cash <- cash_rows()
  sums <- cash[level == "main_group", .(sum = sum(value)), by = .(year, type)]
  totals <- unique(cash[, .(year, type, total)])
  expect_identical(anyDuplicated(totals, by = c("year", "type")), 0L)
  checked <- totals[sums, on = .(year, type)]
  expect_equal(checked$total, checked$sum, tolerance = 1e-12)
})

test_that("the total is the official total, wherever the document has one", {
  totals <- unique(cash_rows()[, .(year, type, total)])[hungarian_sources(), on = .(year, type)]
  checked <- official_totals()[totals, on = .(doc_type, doc_year, year, type), nomatch = 0]
  # The closing accounts of some years have no total (2010-2015), so not every year is
  # checked, but most of them are (all the years by the subtotals: see below)
  expect_gte(nrow(checked), nrow(totals) / 2)
  expect_identical(anyDuplicated(checked, by = c("year", "type")), 0L)
  expect_true(all(abs(checked$total - checked$official) <= rounding_tolerance(16, 0.1)))
})

test_that("the total is the sum of the official subtotals of the functions, every year", {
  hun <- snapshot("HunData")
  subtotals <- hun[level == "function",
                   .(sum = sum(value), n = .N),
                   by = .(doc_type, doc_year, year = as.integer(year), type)]
  totals <- unique(cash_rows()[, .(year, type, total)])[hungarian_sources(), on = .(year, type)]
  checked <- subtotals[totals, on = .(doc_type, doc_year, year, type)]
  expect_false(anyNA(checked$sum))
  expect_true(all(checked$n == length(functions)))
  # Within the rounding of the 16 main groups and of the 5 subtotals
  expect_true(all(abs(checked$total - checked$sum) <= rounding_tolerance(16 + 5 - 1, 0.1)))
})
