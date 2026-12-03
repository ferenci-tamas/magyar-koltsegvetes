# The inputs of the project that aren't downloaded: countries.csv (with countries.R),
# BridgeData.csv, cofog-kod-nev.csv and the aggregates of aggregates.R

testthat::local_edition(3)

# The member states in the protocol order of the EU, and the groups whose averages the
# page shows, as Eurostat defines them (fuggelek.qmd links to the definitions): the 15
# old member states (without the United Kingdom, as it left), the 11 that joined from
# Central and Eastern Europe, and the Visegrád countries
official_groups <- list(
  EU27 = c("BE", "BG", "CZ", "DK", "DE", "EE", "IE", "EL", "ES", "FR", "HR", "IT", "CY",
           "LV", "LT", "LU", "HU", "MT", "NL", "AT", "PL", "PT", "RO", "SI", "SK", "FI", "SE"),
  EU15 = c("BE", "DK", "DE", "IE", "EL", "ES", "FR", "IT", "LU", "NL", "AT", "PT", "FI", "SE"),
  EU11 = c("BG", "CZ", "EE", "HR", "LV", "LT", "HU", "PL", "RO", "SI", "SK"),
  V4 = c("CZ", "HU", "PL", "SK")
)

test_that("countries.csv lists the member states once each, in the EU's protocol order", {
  ct <- project_code()$CountryTable
  expect_identical(ct$geo, official_groups$EU27)
  expect_false(anyNA(ct))
  expect_true(all(nzchar(trimws(ct$name))))
  expect_false(anyDuplicated(ct$name) > 0)
  expect_identical(ct[geo == "HU", name], "Magyarország")
})

test_that("countries.csv defines the groups of countries as Eurostat does", {
  groups <- country_groups()
  expect_setequal(names(groups), names(official_groups))
  for (g in names(official_groups)) {
    expect_setequal(groups[[g]], official_groups[[g]])
  }
  expect_false("UK" %in% groups$EU15)
  # The old and the new member states, with Cyprus and Malta, make up the EU
  expect_length(intersect(groups$EU15, groups$EU11), 0)
  expect_setequal(c(groups$EU15, groups$EU11, "CY", "MT"), groups$EU27)
  expect_true(all(groups$V4 %in% groups$EU11))
  # A group's code can't be mistaken for a country's
  expect_length(intersect(names(groups), groups$EU27), 0)
})

test_that("BridgeData.csv pairs Hungarian and COFOG codes one to one", {
  bridge <- project_csv("BridgeData.csv")
  expect_named(bridge, c("cofog", "huncode"))
  expect_false(anyNA(bridge))
  expect_false(anyDuplicated(bridge$cofog) > 0)
  expect_false(anyDuplicated(bridge$huncode) > 0)
  expect_true(all(grepl("^GF[0-9]{2}([0-9]{2})?$", bridge$cofog)))
  expect_true(all(grepl("^F[0-9]{2}(\\.[a-z])?$", bridge$huncode)))
  # Codes that occur in the data: in Eurostat's, and in the budgets'
  expect_true(all(bridge$cofog %in% eurostat_raw()$cofog))
  expect_true(all(bridge$huncode %in% snapshot("HunData")$huncode))
})

test_that("BridgeData.csv pairs main groups and subgroups as fuggelek.qmd says", {
  bridge <- project_csv("BridgeData.csv")
  main <- \(code) nchar(code) == if (startsWith(code[1], "GF")) 4 else 3
  # A main group with a main group, a subgroup with a subgroup, with the only
  # exception of the public debt, a subgroup in COFOG and a main group in the
  # Hungarian classification
  across <- bridge[main(cofog) != main(huncode)]
  expect_identical(across$cofog, "GF0107")
  expect_identical(across$huncode, "F15")
  expect_match(snapshot("HunData")[huncode == "F15", hunname][1], "Államadósság")
  # And the main groups of paired subgroups correspond: they're paired too, or the
  # COFOG one is made of Hungarian ones including the other (as GF04 of F09-F13)
  aggregates <- project_code()$aggregates
  subs <- bridge[!main(cofog) & !main(huncode)]
  for (i in seq_len(nrow(subs))) {
    cofog_main <- substr(subs$cofog[i], 1, 4)
    hun_main <- substr(subs$huncode[i], 1, 3)
    expect_true(
      any(bridge$cofog == cofog_main & bridge$huncode == hun_main) ||
        hun_main %in% aggregates[[cofog_main]],
      label = paste(subs$cofog[i], "=", subs$huncode[i], "under corresponding main groups")
    )
  }
})

test_that("cofog-kod-nev.csv names every COFOG category once", {
  names <- project_csv("cofog-kod-nev.csv")
  expect_named(names, c("cofog", "cofogMagyar"))
  expect_false(anyDuplicated(names$cofog) > 0)
  expect_true(all(nzchar(trimws(names$cofogMagyar))))
  expect_false(anyDuplicated(names$cofogMagyar) > 0)
  expect_true(all(unique(eurostat_raw()$cofog) %in% names$cofog))
})

test_that("each aggregate is made of codes of the other classification", {
  aggregates <- project_code()$aggregates
  hungarian <- unique(na.omit(snapshot("HunData")$huncode))
  cofog <- setdiff(unique(eurostat_raw()$cofog), "TOTAL")
  for (code in names(aggregates)) {
    is_cofog <- startsWith(code, "GF")
    expect_true(code %in% if (is_cofog) cofog else hungarian, label = code)
    expect_true(all(aggregates[[code]] %in% if (is_cofog) hungarian else cofog),
                label = paste("the parts of", code))
    expect_false(anyDuplicated(aggregates[[code]]) > 0, label = paste("the parts of", code))
    # All of the same level
    expect_length(unique(nchar(aggregates[[code]])), 1)
  }
  # A code is either paired directly or made of others, not both
  bridge <- project_csv("BridgeData.csv")
  expect_length(intersect(names(aggregates), c(bridge$cofog, bridge$huncode)), 0)
})

test_that("the aggregates of F01 and of its subgroups agree", {
  aggregates <- project_code()$aggregates
  subgroups <- grep("^F01\\.", unique(snapshot("HunData")$huncode), value = TRUE)
  # The COFOG aggregates made of F01's subgroups (as GF0101 of F01.a-F01.c), and those
  # of F01's subgroups made of COFOG codes (as F01.f)
  cofog_aggregates <- aggregates[startsWith(names(aggregates), "GF")]
  of_subgroups <- Filter(\(parts) any(parts %in% subgroups), cofog_aggregates)
  of_cofog <- aggregates[intersect(subgroups, names(aggregates))]
  expect_true(all(unlist(of_subgroups) %in% subgroups))
  # Each subgroup is in exactly one of them
  covered <- c(unlist(of_subgroups), names(of_cofog))
  expect_setequal(covered, subgroups)
  expect_false(anyDuplicated(covered) > 0)
  # And together they make up F01, each COFOG code once
  cofog <- c(names(of_subgroups), unlist(of_cofog))
  expect_setequal(cofog, aggregates[["F01"]])
  expect_false(anyDuplicated(cofog) > 0)
})
