# The structure of the data of the page (koltsegvetes-funkcionalis-kiadas.rds): its
# columns, keys, codes, levels and labels

testthat::local_edition(3)

# The columns that the page and the downloads rely on, by their class
required_columns <- c(
  type = "character", geo = "character", year = "integer", huncode = "character",
  cofog = "character", huncodeParent = "character", cofogParent = "character",
  level = "character", value = "numeric", total = "numeric", totalParent = "numeric",
  name = "character", deflatorHICP = "numeric", deflatorGDP = "numeric",
  deflatorP3S13 = "numeric", gdp = "numeric", gdpEUR = "numeric", typeLabel = "factor",
  nameLabel = "factor", prop = "numeric", propgdp = "numeric", propParent = "numeric",
  valuedeflGDP = "numeric", valuedeflP3S13 = "numeric", valuedeflHICP = "numeric",
  yearchr = "character"
)

# The types of data, with their labels in the order the charts list them
type_labels <- c(original_plan = "Tervezet (pénzforgalmi)",
                 actual = "Tényleges (pénzforgalmi)",
                 actual_cofog = "Tényleges (eredményszemléletű)")

test_that("the data have the columns the page relies on, of the right classes", {
  rd <- raw_data()
  expect_s3_class(rd, "data.table")
  expect_true(all(names(required_columns) %in% names(rd)),
              label = toString(setdiff(names(required_columns), names(rd))))
  classes <- vapply(rd[, names(required_columns), with = FALSE], \(x) class(x)[1], "")
  expect_identical(classes, required_columns)
})

test_that("a row is identified by its country, year, type and codes", {
  rd <- raw_data()
  expect_identical(anyDuplicated(rd, by = c("geo", "year", "type", "huncode", "cofog")), 0L)
  expect_false(anyNA(rd[, .(geo, year, type, level, yearchr, typeLabel, nameLabel, name)]))
  # Every row has a code, but the totals, which have none (so there's one of them for
  # each country, year and type)
  expect_identical(is.na(rd$huncode) & is.na(rd$cofog), rd$level == "total")
  expect_identical(rd$yearchr, as.character(rd$year))
  expect_false(is.unsorted(rd$year))
})

test_that("only Hungary has cash-based data, and every country accrual-based data", {
  rd <- raw_data()
  expect_setequal(names(type_labels), unique(rd$type))
  expect_setequal(unique(rd[type != "actual_cofog", geo]), "HU")
  expect_setequal(unique(rd[type == "actual_cofog", geo]), c(member_states(), group_codes()))
})

test_that("the codes are of the Hungarian classification and of COFOG", {
  rd <- raw_data()
  expect_true(all(grepl("^F[0-9]{2}(\\.[a-z])?$", na.omit(rd$huncode))))
  expect_true(all(grepl("^GF[0-9]{2}([0-9]{2})?$", na.omit(rd$cofog))))
  expect_identical(rd$huncodeParent, substr(rd$huncode, 1, 3))
  expect_identical(rd$cofogParent, substr(rd$cofog, 1, 4))
  # The main group of every subgroup is there too, in the data's own classification
  # (the Hungarian one for the cash-based data, COFOG for the accrual-based). In the
  # other, a subgroup may have no main group: as F12.c (= GF0406) in the
  # accrual-based data, as F12 has no COFOG equivalent, only F09-F13 together
  native <- list(huncode = rd[type != "actual_cofog"], cofog = rd[type == "actual_cofog"])
  for (cls in names(native)) {
    parent <- paste0(cls, "Parent")
    codes <- unique(native[[cls]][!is.na(get(cls)),
                                  .(geo, year, type, code = get(cls), parent = get(parent))])
    orphans <- codes[!codes[, .(geo, year, type, parent = code)], on = .(geo, year, type, parent)]
    expect_identical(nrow(orphans), 0L, label = paste("rows whose", parent, "has no row"))
  }
})

test_that("the level of a row is that of its code in the data's own classification", {
  rd <- raw_data()
  # The cash-based data come in the Hungarian classification, the accrual-based in
  # COFOG; a row only coded in the other is a sum of the codes of the data's own (see
  # aggregates.R). So the bridged public debt is a main group (F15) in the former,
  # and a subgroup (GF0107) in the latter. A row without a code is a total (see above)
  code <- rd[, fifelse(type == "actual_cofog", fcoalesce(cofog, huncode), fcoalesce(huncode, cofog))]
  main <- grepl("^G?F[0-9]{2}$", code)
  expect_identical(rd$level, fifelse(is.na(code), "total", fifelse(main, "main_group", "subgroup")))
  expect_setequal(rd[huncode == "F15", unique(paste(type, level))],
                  c("original_plan main_group", "actual main_group", "actual_cofog subgroup"))
})

test_that("each country and group of countries has a total in every year and type of its data", {
  rd <- raw_data()
  # None without, and as many totals as there are countries, years and types: so one
  # for each
  totals <- rd[level == "total"]
  expect_identical(nrow(rd[!totals, on = .(geo, year, type)]), 0L)
  expect_identical(nrow(totals), uniqueN(rd, by = c("geo", "year", "type")))
  # Labelled last, after the categories of both classifications
  expect_identical(unique(as.character(totals$nameLabel)), tail(levels(rd$nameLabel), 1))
})

test_that("the types of data are labelled in the order the charts list them", {
  rd <- raw_data()
  expect_identical(levels(rd$typeLabel), unname(type_labels))
  expect_identical(as.character(rd$typeLabel), unname(type_labels[rd$type]))
})

test_that("each category is named, and labelled with its codes in both classifications", {
  rd <- raw_data()
  code <- project_code()
  hun_names <- unique(snapshot("HunData")[level %in% c("main_group", "subgroup"),
                                          .(huncode, hunname)])
  # A single name for each code in all the documents, as data_prepare.R merges the
  # names by code (several would duplicate rows)
  expect_identical(anyDuplicated(hun_names$huncode), 0L)
  cofog_names <- project_csv("cofog-kod-nev.csv")
  # The Hungarian name wherever there's a Hungarian code (fuggelek.qmd), else COFOG's;
  # the totals, of no code, are named as COFOG's total
  expect_identical(rd[!is.na(huncode), name],
                   hun_names$hunname[match(rd[!is.na(huncode), huncode], hun_names$huncode)])
  expect_identical(rd[is.na(huncode), name],
                   cofog_names$cofogMagyar[match(rd[is.na(huncode), fcoalesce(cofog, "TOTAL")],
                                                 cofog_names$cofog)])
  # Each label names the category, and its code in each classification: the code
  # itself, else the sum it's made of in the other, else a dash. The total has no
  # code, so its label names the main groups it's the sum of in each: all of them, the
  # 16 Hungarian and the 10 of COFOG (see test-data-hungarian.R and test-data-eurostat.R)
  totals <- c(huncode = code$sum_label(sprintf("F%02d", 1:16)),
              cofog = code$sum_label(sprintf("GF%02d", 1:10)))
  expect_identical(unname(totals), c("F01\u2013F16", "GF01\u2013GF10"))
  expected <- rd[, paste0(
    name, " (Magyar: ", fifelse(level == "total", totals[["huncode"]], code$code_label(huncode, cofog)),
    ", COFOG: ", fifelse(level == "total", totals[["cofog"]], code$code_label(cofog, huncode)), ")"
  )]
  expect_identical(as.character(rd$nameLabel), expected)
  # One label for each pair of codes, and the other way round
  pairs <- unique(rd[, .(huncode, cofog, nameLabel)])
  expect_identical(anyDuplicated(pairs, by = c("huncode", "cofog")), 0L)
  expect_identical(anyDuplicated(pairs, by = "nameLabel"), 0L)
  # In the order of the codes, Hungarian first
  expect_identical(levels(rd$nameLabel),
                   unique(as.character(rd[order(huncode, cofog), nameLabel])))
})

test_that("the averages of the groups of countries have no values of their own", {
  rd <- raw_data()[geo %in% group_codes()]
  expect_identical(unique(rd$type), "actual_cofog")
  # Of the categories of COFOG, and of the total
  expect_true(all(!is.na(rd$cofog) | rd$level == "total"))
  for (col in c("value", "total", "totalParent", "gdp", "gdpEUR", "deflatorGDP",
                "deflatorHICP", "deflatorP3S13", "valuedeflGDP", "valuedeflHICP",
                "valuedeflP3S13")) {
    expect_true(all(is.na(rd[[col]])), label = col)
  }
  expect_false(anyNA(rd[, .(prop, propgdp)]))
  expect_false(anyNA(rd[level == "subgroup", propParent]))
})

test_that("the countries' rows have all their values", {
  rd <- country_rows()
  expect_false(anyNA(rd[, .(value, total, prop, propgdp, gdp)]))
  expect_true(all(is.finite(rd$prop)) && all(is.finite(rd$propgdp)))
  # The spending of the main group, wherever the row has a code in the data's own
  # classification (the sums of codes of the other don't belong to its main groups)
  native <- rd[, fifelse(type == "actual_cofog", !is.na(cofog), !is.na(huncode))]
  expect_false(anyNA(rd[native, .(totalParent, propParent)]))
  expect_true(all(is.na(rd[!native, totalParent])))
  expect_true(all(is.finite(rd[native, propParent])))
})

test_that("only the accrual-based data have negative spending", {
  # As fuggelek.qmd explains (as sales of assets), which counts them for Hungary
  rd <- country_rows()
  expect_true(all(rd[type != "actual_cofog", value] >= 0))
  expect_true(all(rd$total > 0))
})
