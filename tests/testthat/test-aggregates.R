# The helpers of aggregates.R: sum_label(), code_label(), written_out() and
# aggregate_rows()

testthat::local_edition(3)

test_that("sum_label() writes the runs of three or more consecutive codes as ranges", {
  sum_label <- project_code()$sum_label
  expect_identical(sum_label(paste0("GF010", 1:6)), "GF0101\u2013GF0106")
  expect_identical(sum_label(c("F09", "F10", "F11", "F12", "F13")), "F09\u2013F13")
  expect_identical(sum_label(c("F01.c", "F01.a", "F01.b")), "F01.a\u2013F01.c")
  expect_identical(sum_label(c("F01", "F15")), "F01 + F15")
  expect_identical(sum_label(c("F01.d", "F01.e")), "F01.d + F01.e")
  expect_identical(sum_label(c("GF0102", "GF0103", "GF0105", "GF0106")),
                   "GF0102 + GF0103 + GF0105 + GF0106")
  # Runs don't cross from one main group to another
  expect_identical(sum_label(c("F01.a", "F02.b", "F02.c", "F02.d")), "F01.a + F02.b\u2013F02.d")
  expect_identical(sum_label("F05"), "F05")
})

test_that("code_label() gives the code, else the sum that makes it up, else a dash", {
  code <- project_code()
  expect_identical(code$code_label(c("F05", NA, NA), c("GF07", "F01", NA)),
                   c("F05", code$aggregate_of[["F01"]], "-"))
  expect_identical(code$aggregate_of[["F01"]], "GF0101\u2013GF0106")
})

test_that("written_out() lists each aggregate of a classification with its parts", {
  code <- project_code()
  for (prefix in c("GF", "F")) {
    items <- strsplit(code$written_out(prefix), ", ", fixed = TRUE)[[1]]
    defined <- names(code$aggregates)[startsWith(names(code$aggregates), prefix)]
    expect_identical(sub(" = .*", "", items), defined)
    for (i in seq_along(items)) {
      expect_identical(strsplit(sub(".* = ", "", items[i]), " + ", fixed = TRUE)[[1]],
                       code$aggregates[[defined[i]]])
    }
  }
})

test_that("aggregate_rows() sums the parts by country, year and type", {
  aggregate_rows <- project_code()$aggregate_rows
  parts <- c("F01", "F15", "F09", "F10", "F11", "F12", "F13",
             "F01.a", "F01.b", "F01.c", "F01.d", "F01.e")
  toy <- rbind(
    data.table(geo = "HU", year = 2020L, type = "actual", huncode = parts, cofog = NA_character_,
               level = "x", value = seq_along(parts)),
    data.table(geo = "HU", year = 2021L, type = "actual", huncode = parts, cofog = NA_character_,
               level = "x", value = 10 * seq_along(parts))
  )
  rows <- aggregate_rows(toy, from = "huncode")
  expect_setequal(names(rows), c("geo", "year", "type", "value", "cofog", "huncode", "level"))
  expect_true(all(is.na(rows$huncode)))
  setkey(rows, year, cofog)
  expect_identical(rows[year == 2020, cofog], c("GF01", "GF0101", "GF0104", "GF04"))
  expect_equal(rows[year == 2020, value], c(1 + 2, 8 + 9 + 10, 11 + 12, 3 + 4 + 5 + 6 + 7))
  expect_equal(rows[year == 2021, value], 10 * rows[year == 2020, value])
  expect_identical(rows[year == 2020, level], c("main_group", "subgroup", "subgroup", "main_group"))
})

test_that("aggregate_rows() also works the other way round, from COFOG codes", {
  aggregate_rows <- project_code()$aggregate_rows
  cofog <- c(paste0("GF010", 1:6), "GF0301", "GF0305", "GF0306", paste0("GF090", 5:8))
  toy <- data.table(geo = c("AT", "BE"), year = 2020L, type = "actual_cofog",
                    cofog = rep(cofog, each = 2), huncode = NA_character_, level = "x", value = 1)
  rows <- aggregate_rows(toy, from = "cofog")
  setkey(rows, geo, huncode)
  expect_identical(rows[geo == "AT", huncode], c("F01", "F01.f", "F03.b", "F04.d"))
  expect_equal(rows[geo == "AT", value], c(6, 4, 3, 4))
  expect_identical(rows[geo == "AT", level], c("main_group", "subgroup", "subgroup", "subgroup"))
  expect_true(all(is.na(rows$cofog)))
})

test_that("aggregate_rows() leaves out, with a warning, the sums of which a part has no value", {
  aggregate_rows <- project_code()$aggregate_rows
  parts <- c("F01", "F15", "F09", "F10", "F11", "F12", "F13",
             "F01.a", "F01.b", "F01.c", "F01.d", "F01.e")
  toy <- rbind(
    data.table(geo = "HU", year = 2020L, type = "actual", huncode = parts, cofog = NA_character_,
               level = "x", value = 1),
    # In 2021, F15 has no row, and F01.e no value
    data.table(geo = "HU", year = 2021L, type = "actual", huncode = setdiff(parts, "F15"),
               cofog = NA_character_, level = "x", value = c(rep(1, 10), NA))
  )
  expect_warning(
    expect_warning(rows <- aggregate_rows(toy, from = "huncode"),
                   "GF01 is left out where a part of it has no value: HU 2021 actual (F15)",
                   fixed = TRUE),
    "GF0104 is left out where a part of it has no value: HU 2021 actual (F01.e)", fixed = TRUE
  )
  setkey(rows, year, cofog)
  expect_identical(rows[year == 2020, cofog], c("GF01", "GF0101", "GF0104", "GF04"))
  # Of 2021, only the sums of which every part has a value, not those of the others
  expect_identical(rows[year == 2021, cofog], c("GF0101", "GF04"))
  expect_equal(rows[year == 2021, value], c(3, 5))
})

test_that("aggregate_rows() counts the cases it leaves out beyond the first five", {
  aggregate_rows <- project_code()$aggregate_rows
  cofog <- c(paste0("GF010", 1:6), "GF0301", "GF0305", "GF0306", paste0("GF090", 5:8))
  # GF0306 has no value in the last 7 of 8 countries, so F03.b is left out there
  toy <- data.table(geo = rep(c("AT", "BE", "BG", "CY", "CZ", "DE", "DK", "EE"), each = length(cofog)),
                    year = 2020L, type = "actual_cofog", cofog = cofog,
                    huncode = NA_character_, level = "x", value = 1)
  toy[cofog == "GF0306" & geo != "AT", value := NA]
  expect_warning(rows <- aggregate_rows(toy, from = "cofog"),
                 "F03.b is left out where a part of it has no value: BE 2020 actual_cofog (GF0306); BG 2020 actual_cofog (GF0306); CY 2020 actual_cofog (GF0306); CZ 2020 actual_cofog (GF0306); DE 2020 actual_cofog (GF0306) and 2 more",
                 fixed = TRUE)
  expect_identical(rows[huncode == "F03.b", geo], "AT")
  expect_identical(rows[huncode == "F01", .N], 8L)
})

test_that("aggregate_rows() stops if a part has no data at all", {
  aggregate_rows <- project_code()$aggregate_rows
  toy <- data.table(geo = "HU", year = 2020L, type = "actual",
                    huncode = c("F01", "F09", "F10", "F11", "F12", "F13", "F01.a", "F01.b",
                                "F01.c", "F01.d", "F01.e"),
                    cofog = NA_character_, level = "x", value = 1)
  expect_error(aggregate_rows(toy, from = "huncode"), "GF01: no data for F15", fixed = TRUE)
})
