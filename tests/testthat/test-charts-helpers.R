# The helpers of charts.R that don't draw: the units and scales, the checks of the
# arguments, the order of the countries, and the data that the charts embed in the
# page (computed here anew from the data)

testthat::local_edition(3)

# The environment of the page, with charts.R sourced (see page())
helpers <- function() page()$env

# The JSON in the element `<script type="application/json" id="id">` of the HTML
# `html`, parsed (null as NULL)
element_json <- function(html, id) {
  re <- sprintf('<script type="application/json" id="%s">(.*?)</script>', id)
  m <- regmatches(html, regexec(re, html, perl = TRUE))[[1]]
  if (!length(m)) stop("No element ", id)
  jsonlite::fromJSON(m[2], simplifyVector = FALSE)
}

# A list of numbers or nulls as a numeric vector, with NA for null
numbers <- function(x) vapply(x, \(v) if (is.null(v)) NA_real_ else as.numeric(v), 0)

test_that("split_sorted() orders the groups by their bytes, whatever the collation", {
  h <- helpers()
  f <- c("Általános", "Bányászat", "A főcsoportokba", "Államadósság", "propgdp", "propParent")
  x <- seq_along(f)
  in_c <- withr::with_collate("C", h$split_sorted(x, f))
  # In the system's collation, and in the others this system has
  for (collation in c("", other_collations())) {
    expect_identical(withr::with_collate(collation, h$split_sorted(x, f)), in_c,
                     label = paste("the groups in the collation", collation))
  }
  expect_identical(names(in_c), sort(f, method = "radix"))
  expect_identical(unname(unlist(in_c[f])), x)
})

test_that("filter_radio_dependent() offers text in Hungarian order, whatever the collation", {
  h <- helpers()
  data <- data.table(group = c("Zala", "Bence", "Ábrahám", "Anna", "anna"), parent = "x")
  offered <- \(collation) withr::with_collate(collation, {
    tags <- h$filter_radio_dependent("t", "T:", data, ~group, "p", ~parent)
    html <- as.character(htmltools::renderTags(tags)$html)
    xml2::xml_attr(xml2::xml_find_all(xml2::read_html(html), "//input[@type='radio']"), "value")
  })
  expect_identical(offered("C"), stringi::stri_sort(data$group, locale = "hu"))
  expect_identical(offered(""), offered("C"))
  # (Ábrahám before Anna, as Á only differs from A after the other letters)
  expect_lt(match("Ábrahám", offered("C")), match("Anna", offered("C")))
})

test_that("country_data() is the same whatever the order of the columns", {
  h <- helpers()
  a <- h$country_data(c("propgdp", "prop", "propParent"))
  b <- h$country_data(c("propParent", "propgdp", "prop", "prop"))
  expect_identical(a$values, b$values)
  expect_identical(a$values_id, b$values_id)
  expect_identical(a$values_id, "country_values_prop_propParent_propgdp")
  expect_identical(names(a$values[[1]]), c("prop", "propParent", "propgdp"))
  # So the charts of the same columns make the same file, of the same version
  expect_identical(h$country_values_dependency(a$values_id, a$values)$version,
                   h$country_values_dependency(b$values_id, b$values)$version)
})

test_that("axis_names() names each column's axis in its order, and refuses what it can't name", {
  h <- helpers()
  shares <- c("propgdp", "prop", "propParent")
  # A name for each column, in their order, whatever the columns' own names
  expect_identical(h$axis_names(c(x = "prop", y = "propgdp")),
                   rev(h$axis_names(c("propgdp", "prop"))))
  expect_length(h$axis_names(shares, "base", contrast = TRUE), 3)
  # A comparison ends saying what it compares with, and how
  expect_match(h$axis_names(shares, "base"), "\\[a bázisévi érték többszörösében\\]$")
  expect_match(h$axis_names(shares, "previous", difference = TRUE),
               "\\[eltérés az előző évtől, százalékpont\\]$")
  expect_match(h$axis_names(shares, "year"), "\\[az összehasonlítási évi érték többszörösében\\]$")
  expect_match(h$axis_names(c("valuedeflGDP", "valuedeflP3S13"), "base", difference = TRUE),
               "\\[eltérés a bázisévtől, Mrd Ft\\]$")
  # Both measures, as the contrast and the waterfall charts take them
  both <- h$axis_names_by_measure(shares, "previous", contrast = TRUE)
  expect_named(both, c("ratio", "difference"))
  expect_identical(both$ratio, h$axis_names(shares, "previous", contrast = TRUE))
  expect_identical(both$difference,
                   h$axis_names(shares, "previous", difference = TRUE, contrast = TRUE))
  # What it has no names for
  expect_error(h$axis_names("value", "base"), "column value compared")
  expect_error(h$axis_names("valuedeflGDP", contrast = TRUE), "column valuedeflGDP contrasted")
  expect_error(h$axis_names("propgdp_typo"), "column propgdp_typo")
  expect_error(h$axis_names(shares, "year", contrast = TRUE), "base year or with the previous")
  expect_error(h$axis_names(shares, "next"), "`compared` must be")
})

test_that("unit_suffix_for() puts a space before a unit, but not before %", {
  h <- helpers()
  expect_identical(h$unit_suffix_for("%"), "%")
  expect_identical(h$unit_suffix_for(""), "")
  expect_identical(h$unit_suffix_for("Mrd Ft"), " Mrd Ft")
})

test_that("the differences of percentages are in percentage points", {
  h <- helpers()
  expect_identical(h$difference_unit("%"), "százalékpont")
  expect_identical(h$difference_unit("Mrd Ft"), "Mrd Ft")
  expect_identical(h$compared_values(TRUE, "%"), list(unit = " százalékpont", digits = 1L))
  expect_identical(h$compared_values(TRUE, "Mrd Ft"), list(unit = " Mrd Ft", digits = 1L))
  expect_identical(h$compared_values(FALSE, "Mrd Ft"), list(unit = "", digits = 2L))
})

test_that("ratio_scale() puts each tick at its place on the log scale, the ends as bounds", {
  h <- helpers()
  scale <- h$ratio_scale(2, c(0.5, 0.8, 1, 1.25, 2))
  expect_identical(scale$max, 2)
  expect_equal(vapply(scale$ticks, `[[`, 0, "position"), (log2(c(0.5, 0.8, 1, 1.25, 2)) + 1) / 2)
  expect_identical(vapply(scale$ticks, `[[`, "", "label"),
                   c("\u2264 0,5", "0,8", "1", "1,25", "\u2265 2"))
  for (name in names(h$ratio_scales)) {
    scale <- h$ratio_scales[[name]]
    positions <- vapply(scale$ticks, `[[`, 0, "position")
    expect_equal(positions[c(1, 3, length(positions))], c(0, 0.5, 1), label = name)
    expect_false(is.unsorted(positions, strictly = TRUE), label = name)
    labels <- vapply(scale$ticks, `[[`, "", "label")
    values <- as.numeric(sub(",", ".", sub("^[\u2264\u2265] ", "", labels), fixed = TRUE))
    expect_equal(positions, (log(values) / log(scale$max) + 1) / 2, label = name)
  }
})

test_that("chart_comparisons() refuses what a chart can't show", {
  h <- helpers()
  comparisons <- function(...) {
    args <- modifyList(list(relative_axis_name = NULL, relative_title = "t",
                            difference_axis_name = NULL, previous_axis_name = NULL,
                            previous_difference_axis_name = NULL, previous_title = "t",
                            display = "value"), list(...))
    do.call(h$chart_comparisons, args)
  }
  expect_error(comparisons(difference_axis_name = "d"), "Only a chart that switches")
  expect_error(comparisons(previous_axis_name = "p"), "Only a chart that switches")
  expect_error(comparisons(relative_axis_name = "r", previous_axis_name = "p",
                           difference_axis_name = "d"), "previous_difference_axis_name")
  expect_error(comparisons(relative_axis_name = "r", previous_difference_axis_name = "pd"),
               "previous_difference_axis_name")
  expect_error(comparisons(display = "relative"), "Only a chart that switches")
  expect_error(comparisons(relative_axis_name = "r", display = "previous"), "previous year")
  expect_length(comparisons(), 0)
  expect_named(comparisons(relative_axis_name = "r"), "relative")
  all <- comparisons(relative_axis_name = "r", relative_title = "rt", difference_axis_name = "d",
                     previous_axis_name = "p", previous_difference_axis_name = "pd",
                     previous_title = "pt")
  expect_named(all, c("relative", "relativeDifference", "previous", "previousDifference"))
  expect_identical(all$relative, list(axis = "r", title = "rt"))
  expect_identical(all$relativeDifference, list(axis = "d", title = "rt"))
  expect_identical(all$previous, list(axis = "p", title = "pt"))
  expect_identical(all$previousDifference, list(axis = "pd", title = "pt"))
})

test_that("category_chart() refuses the combinations it can't draw", {
  h <- helpers()
  expect_error(h$category_chart("prop", "a", "%", stack = TRUE, base_year = 2025),
               "both stacked and relative")
  expect_error(h$category_chart("prop", "a", "%", stack = TRUE, heatmap = TRUE),
               "both stacked and a heatmap")
  expect_error(h$category_chart("prop", "a", "%", heatmap = TRUE, parts = FALSE), "shows parts")
  expect_error(h$category_chart("prop", "a", "%", relative_axis_name = "r"),
               "Only a chart with a base year")
})

test_that("ablative() adds -tól or -től by vowel harmony, to a number as it's said", {
  h <- helpers()
  # Every name of the charts of the countries, as the title of the waterfall chart
  # names the one compared with
  expected <- c(
    "Ausztria" = "Ausztriától", "Belgium" = "Belgiumtól", "Bulgária" = "Bulgáriától",
    "Ciprus" = "Ciprustól", "Csehország" = "Csehországtól", "Dánia" = "Dániától",
    "Észtország" = "Észtországtól", "Finnország" = "Finnországtól",
    "Franciaország" = "Franciaországtól", "Görögország" = "Görögországtól",
    "Hollandia" = "Hollandiától", "Horvátország" = "Horvátországtól",
    "Írország" = "Írországtól", "Lengyelország" = "Lengyelországtól",
    "Lettország" = "Lettországtól", "Litvánia" = "Litvániától",
    "Luxemburg" = "Luxemburgtól", "Magyarország" = "Magyarországtól",
    "Málta" = "Máltától", "Németország" = "Németországtól",
    "Olaszország" = "Olaszországtól", "Portugália" = "Portugáliától",
    "Románia" = "Romániától", "Spanyolország" = "Spanyolországtól",
    "Svédország" = "Svédországtól", "Szlovákia" = "Szlovákiától",
    "Szlovénia" = "Szlovéniától",
    "EU27" = "EU27-től", "EU15" = "EU15-től", "EU11" = "EU11-től", "V4" = "V4-től"
  )
  names <- unname(c(h$country_names, h$group_names))
  expect_setequal(names, names(expected))
  expect_identical(setNames(h$ablative(names), names)[names(expected)], expected)
  # Front vowels, alone or after a back one, and the neutral ones (e, é, i, í) alone
  expect_identical(h$ablative(c("Győr", "Bécs", "Chile", "Szentendre", "Peru", "Kréta")),
                   c("Győrtől", "Bécstől", "Chilétől", "Szentendrétől", "Perutól", "Krétától"))
  # By the last word of the number: the units, else the tens, száz, ezer or millió
  expect_identical(h$ablative(c("G7", "G20", "2023", "1990", "100", "2000", "1000000", "0")),
                   c("G7-től", "G20-tól", "2023-tól", "1990-től", "100-tól", "2000-től",
                     "1000000-tól", "0-tól"))
  expect_error(h$ablative("EU"), "abbreviation")
})

test_that("definite_article() is az before a vowel sound, of an abbreviation's first letter", {
  h <- helpers()
  # The abbreviations said letter by letter (as "em-té-á", "bé-ká-vé")
  expect_identical(
    h$definite_article(c("EU27", "EU15", "EU11", "V4", "EA20", "G7", "MTA", "BKV",
                         "Ausztria", "Észtország", "Magyarország")),
    c("az", "az", "az", "a", "az", "a", "az", "a", "az", "az", "a")
  )
  expect_error(h$definite_article("1990"), "article")
})

test_that("the waterfall chart's title names the groups of countries after their article", {
  h <- helpers()
  countries <- c("Ausztria", "EU27", "EU15", "EU11", "V4", "Magyarország")
  forms <- h$country_title_forms(countries)
  expect_identical(unlist(forms$from), setNames(
    c("Ausztriától", "az EU27-től", "az EU15-től", "az EU11-től", "a V4-től",
      "Magyarországtól"), countries))
  expect_identical(unlist(forms$to), setNames(
    c("Ausztria", "az EU27", "az EU15", "az EU11", "a V4", "Magyarország"), countries))
})

test_that("the title of the waterfall chart of two years suffixes them by vowel harmony", {
  h <- helpers()
  # By the last word of the number as it's said: öt, tíz, három, húsz, hat, hét, ezer
  years <- c("1995", "2010", "2003", "2020", "2026", "2027", "2000")
  forms <- h$year_title_forms(years)
  expect_identical(unlist(forms$from), setNames(
    c("1995-ről", "2010-ről", "2003-ról", "2020-ról", "2026-ról", "2027-ről", "2000-ről"),
    years))
  expect_identical(unlist(forms$to), setNames(
    c("1995-re", "2010-re", "2003-ra", "2020-ra", "2026-ra", "2027-re", "2000-re"), years))
})

test_that("year_waterfall_chart() needs the names of the axis of both measures to show the ratios", {
  h <- helpers()
  expect_error(h$year_waterfall_chart("prop", list(ratio = "r"), "%"), "`axis_name` must be")
  expect_error(h$year_waterfall_chart("prop", "d", "%", contrast = "ratio"),
               "names their axis")
})

test_that("year_waterfall_chart() hides the buttons of the display if it shows the ratios at first", {
  h <- helpers()
  # The div around them, in the chart's HTML
  cell <- \(contrast) {
    chart <- h$year_waterfall_chart("propgdp", list(ratio = "r", difference = "d"), "%",
                                    contrast = contrast, id = "t")
    html <- xml2::read_html(as.character(htmltools::renderTags(chart)$html))
    xml2::xml_parent(xml2::xml_find_first(html, "//fieldset[@id='t_display_choice']"))
  }
  expect_false(is.na(xml2::xml_attr(cell("ratio"), "hidden")))
  expect_true(is.na(xml2::xml_attr(cell("difference"), "hidden")))
})

test_that("country_waterfall_chart() refuses to compare a country with itself", {
  h <- helpers()
  expect_error(h$country_waterfall_chart("prop", "a", "%", from = "HU", to = "HU"),
               "must be different")
})

test_that("country_waterfall_chart() needs the names of the axis of both measures to show the ratios", {
  h <- helpers()
  expect_error(h$country_waterfall_chart("prop", list(ratio = "r"), "%"), "`axis_name` must be")
  expect_error(h$country_waterfall_chart("prop", list("r", "d"), "%"), "`axis_name` must be")
  expect_error(h$country_waterfall_chart("prop", "d", "%", contrast = "ratio"),
               "names their axis")
})

test_that("country_waterfall_chart() hides the buttons of the display if it shows the ratios at first", {
  h <- helpers()
  # The div around them, in the chart's HTML
  cell <- \(contrast) {
    chart <- h$country_waterfall_chart("propgdp", list(ratio = "r", difference = "d"), "%",
                                       contrast = contrast, id = "t")
    html <- xml2::read_html(as.character(htmltools::renderTags(chart)$html))
    xml2::xml_parent(xml2::xml_find_first(html, "//fieldset[@id='t_display_choice']"))
  }
  expect_false(is.na(xml2::xml_attr(cell("ratio"), "hidden")))
  expect_true(is.na(xml2::xml_attr(cell("difference"), "hidden")))
})

test_that("country_order() puts the chosen ones first, then the others in Hungarian order", {
  h <- helpers()
  countries <- unname(c(h$country_names, h$group_names))
  order <- h$country_order(c("HU", "EU27"), countries)
  expect_identical(order$first, c("Magyarország", "EU27"))
  expect_identical(order$all[1:2], order$first)
  others <- order$all[-(1:2)]
  expect_setequal(others, setdiff(countries, order$first))
  expect_identical(others, stringi::stri_sort(others, locale = "hu"))
  # É goes with E (not after Z, as in the order of the characters)
  expect_lt(match("Észtország", others), match("Finnország", others))
  expect_gt(match("Észtország", others), match("Dánia", others))
  expect_error(h$country_order(c("HU", "XX"), countries), "XX")
})

test_that("round_for_chart() gives the amounts in Mrd Ft, and the shares to 6 digits", {
  h <- helpers()
  dt <- data.table(value = 1234567.891, valuedeflGDP = 0.04, prop = 1 / 3,
                   propgdp = 12.3456789, propParent = 99.99999, other = pi)
  out <- h$round_for_chart(copy(dt), names(dt))
  expect_identical(out$value, round(1234567.891 / 1000, 4))
  expect_identical(out$valuedeflGDP, round(0.04 / 1000, 4))
  expect_identical(out$prop, signif(1 / 3, 6))
  expect_identical(out$propgdp, signif(12.3456789, 6))
  expect_identical(out$propParent, signif(99.99999, 6))
  expect_identical(out$other, pi)
})

test_that("percent_axis_max() caps only the axes of percentages", {
  h <- helpers()
  expect_null(h$percent_axis_max("Mrd Ft"))
  expect_match(as.character(h$percent_axis_max("%")), "kiadas.percentAxisMax(false)", fixed = TRUE)
  expect_match(as.character(h$percent_axis_max("%", stacked = TRUE)),
               "kiadas.percentAxisMax(true)", fixed = TRUE)
})

test_that("heatmap_row_names() names the rows by their codes", {
  h <- helpers()
  paths <- data.table(code = c("F01", "F02", "F01"),
                      nameLabel = factor(c("a (Magyar: F01)", "b (Magyar: F02)", "a (Magyar: F01)")))
  expect_identical(h$heatmap_row_names(paths), list(F01 = "a (Magyar: F01)", F02 = "b (Magyar: F02)"))
})

test_that("hu_values() indexes each category's rows by type, in the order of the years", {
  h <- helpers()
  hu <- h$HURawData
  values <- h$hu_values(c("value", "prop"))
  html <- as.character(htmltools::renderTags(values$elements)$html)
  rows <- element_json(html, values$rows)
  expect_identical(unlist(rows$yearchr), hu$yearchr)
  indices <- rbindlist(lapply(names(rows$groups), \(category) {
    rbindlist(lapply(names(rows$groups[[category]]), \(type) {
      data.table(category = category, type = type, i = unlist(rows$groups[[category]][[type]]) + 1L)
    }))
  }))
  # Every row once, under its category and type, in the order of the years
  expect_setequal(indices$i, seq_len(nrow(hu)))
  expect_false(anyDuplicated(indices$i) > 0)
  expect_identical(indices$category, as.character(hu$nameLabel[indices$i]))
  expect_identical(indices$type, as.character(hu$typeLabel[indices$i]))
  expect_false(any(indices[, is.unsorted(hu$year[i], strictly = TRUE), by = .(category, type)]$V1))
  # The values of each column, rounded as the charts show them
  expect_equal(numbers(element_json(html, values$columns$value)), round(hu$value / 1000, 4),
               tolerance = 1e-14)
  expect_equal(numbers(element_json(html, values$columns$prop)), signif(hu$prop, 6),
               tolerance = 1e-14)
})

test_that("plan_actual_data() pairs each category's plan and actual spending by year", {
  h <- helpers()
  data <- h$plan_actual_data("value")
  json <- jsonlite::fromJSON(as.character(data$element$children[[1]]), simplifyVector = FALSE)
  hu <- h$HURawData
  paths <- h$CategoryPaths[classification == "Magyar"]
  long <- paths[, .(code = node, label = as.character(nameLabel), year = hu$yearchr[key],
                    type = hu$type[key], value = round(hu$value[key] / 1000, 4),
                    share = hu$prop[key])][type %in% c("original_plan", "actual")]
  wide <- dcast(long, code + label + year ~ type, value.var = "value")
  both <- wide[!is.na(original_plan) & !is.na(actual)]
  # The categories with both in some year, in the order of their codes, and the years
  # from the first to the last with both
  codes <- sort(unique(both$code))
  years <- as.character(seq(min(as.integer(both$year)), max(as.integer(both$year))))
  expect_identical(unlist(json$codes), codes)
  expect_identical(unlist(json$labels), unique(long[, .(code, label)])[match(codes, code), label])
  expect_identical(unlist(json$years), years)
  expected <- wide[CJ(code = codes, year = years), on = .(code, year)]
  expected <- long[type == "original_plan", .(code, year, spending = signif(share, 6))][
    expected, on = .(code, year)]
  setorder(expected, code, year)
  expected[, `:=`(ratio = signif(fifelse(original_plan > 0, actual / original_plan, NA_real_), 6),
                  difference = round(actual - original_plan, 4))]
  flat <- \(x) unlist(lapply(x, numbers))
  expect_equal(flat(json$plan), expected$original_plan, tolerance = 1e-14)
  expect_equal(flat(json$actual), expected$actual, tolerance = 1e-14)
  expect_equal(flat(json$ratio), expected$ratio, tolerance = 1e-12)
  expect_equal(flat(json$difference), expected$difference, tolerance = 1e-12)
  expect_equal(flat(json$spending), expected$spending, tolerance = 1e-12)
  # "Összes" first, showing the main groups; a main group shows its subgroups, or
  # itself if it has none
  expect_identical(data$choices$main[1], "Összes")
  shown <- \(choice) codes[unlist(data$shown[[choice]]) + 1L]
  expect_setequal(shown("Összes"), codes[nchar(codes) == 3])
  for (choice in setdiff(names(data$shown), "Összes")) {
    code <- unique(long[label == choice, code])
    subgroups <- codes[startsWith(codes, paste0(code, "."))]
    expect_setequal(shown(choice), if (length(subgroups)) subgroups else code)
  }
  expect_identical(data$slots, max(lengths(data$shown)))
})

test_that("country_data() gives each country's value of each category, year and column", {
  h <- helpers()
  columns <- c("prop", "propgdp", "propParent")
  data <- h$country_data(columns)
  # Of each category of COFOG, and of the total, which has no code
  rows <- raw_data()[type == "actual_cofog" & (!is.na(cofog) | level == "total")]
  codes <- sort(unique(rows$geo))
  expect_identical(data$countries, unname(c(h$country_names, h$group_names)[codes]))
  expect_identical(data$groups, unname(h$group_names))
  # Each main group before its subgroups, and the total apart, as a category of neither
  expect_identical(data$categories$code, sort(unique(rows[!is.na(cofog), cofog])))
  expect_identical(data$total, unique(rows[level == "total", .(label = as.character(nameLabel), name)]))
  expect_identical(data$total$label, h$total_label)
  got <- rbindlist(lapply(names(data$values), \(label) {
    rbindlist(lapply(columns, \(column) {
      by_year <- data$values[[label]][[column]]
      rbindlist(lapply(names(by_year), \(year) {
        data.table(label = label, column = column, yearchr = year, geo = codes, got = by_year[[year]])
      }))
    }))
  }))
  expected <- melt(rows[, c(list(label = as.character(nameLabel), yearchr = yearchr, geo = geo),
                            .SD), .SDcols = columns],
                   id.vars = c("label", "yearchr", "geo"), variable.name = "column",
                   value.name = "expected", variable.factor = FALSE)
  checked <- expected[got, on = .(label, column, yearchr, geo)]
  # To 6 significant digits, as round_for_chart() rounds the percentages
  expect_equal(checked$got, signif(checked$expected, 6), tolerance = 0)
  expect_identical(nrow(expected[!got, on = .(label, column, yearchr, geo)]), 0L,
                   label = "values left out")
  # The members of each group of countries, by its name, at their positions among the
  # countries, and how many it has (which the tooltips tell: see kiadas.groupName())
  expect_named(data$members, names(h$country_groups))
  for (g in names(h$country_groups)) {
    expect_identical(data$members[[g]]$size, length(h$country_groups[[g]]))
    expect_setequal(data$countries[unlist(data$members[[g]]$positions) + 1L],
                    unname(h$country_names[h$country_groups[[g]]]))
  }
})
