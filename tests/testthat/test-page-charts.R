# The charts of kiadas.qmd as knitting makes them (see page()): that every label
# names what it labels (the axis names of the columns in each comparison, the radio
# buttons, the titles), that the units agree, and that the page's elements have
# unique ids. (tests/regression.R only tells whether the page works as an earlier
# version did, so a wrong label that was there before passes it)

testthat::local_edition(3)

# What each column that the charts plot is, as its labels must say: a pattern that
# its axis names must match (`axis`), one that the label of its radio button must
# match (`button`), and the unit of its values (`unit`). Matched ignoring case, with
# the line breaks of the names as spaces
column_meanings <- list(
  value = list(axis = "kiadás \\[mrd ft\\]", button = NA, unit = "Mrd Ft"),
  prop = list(axis = "összes kiadás", button = "^összes kiadás$", unit = "%"),
  propgdp = list(axis = "\\bgdp\\b", button = "^gdp$", unit = "%"),
  propParent = list(axis = "főcsoport", button = "^főcsoport kiadásai$", unit = "%"),
  valuedeflGDP = list(axis = "gdp implicit árindex", button = "^bruttó hazai termék$",
                      unit = "Mrd Ft"),
  valuedeflP3S13 = list(axis = "kormányzat végső fogyasztási kiadásának implicit árindexe",
                        button = "^kormányzat végső fogyasztási kiadása$", unit = "Mrd Ft"),
  valuedeflHICP = list(axis = "fogyasztói árindex", button = "^fogyasztói árindex$",
                       unit = "Mrd Ft"),
  ratio = list(axis = "hányados", button = "^hányados$", unit = ""),
  difference = list(axis = "különbség", button = "^különbség$", unit = "Mrd Ft")
)

# What the axis names must say of what the chart shows: the values themselves
# ("value"), a comparison (by its key, see chart_comparisons() in charts.R), or in a
# waterfall chart, the differences between two countries. A pattern the name must
# match (`must`), and one it mustn't (`not`)
mode_meanings <- list(
  value = list(must = NULL, not = "bázisév|előző év|többszörös|eltérés"),
  relative = list(must = "bázisévi érték többszörösében", not = "előző év|eltérés"),
  relativeDifference = list(must = "eltérés a bázisévtől", not = "előző év|többszörös"),
  previous = list(must = "előző évi érték többszörösében", not = "bázisév|eltérés"),
  previousDifference = list(must = "eltérés az előző évtől", not = "bázisév|többszörös"),
  waterfall = list(must = "eltérés az összehasonlítási alaptól",
                   not = "bázisév|előző év|többszörös")
)

# Whether `x` matches the pattern `pattern`, as above
matches <- function(x, pattern) grepl(pattern, squish(x), ignore.case = TRUE, perl = TRUE)

# Every axis name of every chart: the names of the y axis by column in the data of its
# render hooks (with the comparison they're for, if any), or for a chart of a single
# column without them, the name of its y axis. A row for each, with the chart's id,
# the function that made it, its unit, the comparison ("value" for the values
# themselves, "waterfall" in a waterfall chart), the column and the name
axis_names <- function() cached("axis_names", {
  rbindlist(lapply(page()$charts, \(chart) {
    widget <- chart$widgets[[1]]
    found <- unlist(lapply(hook_data(widget), \(data) find_key(data, "axisNames")),
                    recursive = FALSE)
    rows <- rbindlist(lapply(found, \(f) data.table(
      mode = if (grepl("(^|/)modes/", f$path)) sub(".*modes/([^/]+).*", "\\1", f$path) else "value",
      column = names(f$value), label = unlist(f$value)
    )))
    if (!nrow(rows) && length(chart$args$var) == 1 && chart$fun != "plan_actual_chart") {
      rows <- data.table(mode = "value", column = chart$args$var,
                         label = widget$x$opts$yAxis[[1]]$name)
    }
    if (!nrow(rows)) return(NULL)
    if (chart$fun == "country_waterfall_chart") rows[mode == "value", mode := "waterfall"]
    unique(rows)[, `:=`(chart = names(chart$widgets), fun = chart$fun, unit = chart$args$unit)]
  }))
})

test_that("the page is the same whatever the collation of the R session", {
  # The charts sort the ids and the keys of the page's data by their bytes, and what
  # the page shows in order in Hungarian alphabetical order (see split_sorted() in
  # charts.R), so a page rendered in any locale is the same, also as the rendered
  # docs/ are compared with the page in the system's collation (see test-docs.R)
  collations <- other_collations()
  skip_if(!length(collations), "no collation to compare with but the system's")
  for (collation in collations) {
    other <- evaluate_page(collation)
    for (k in seq_along(other$charts)) {
      label <- sprintf("the chart at line %d in %s", other$charts[[k]]$line, collation)
      expect_identical(other$charts[[k]]$html, page()$charts[[k]]$html, label = label)
      expect_identical(other$charts[[k]]$files, page()$charts[[k]]$files,
                       label = paste("the files of data of", label))
    }
  }
})

test_that("the charts of the countries share a single file of values, which they make the same", {
  files <- unlist(lapply(page()$charts, `[[`, "files"))
  countries <- files[startsWith(names(files), "country_values_")]
  # The four charts of the countries (with the waterfall chart, which asks for the
  # same columns)
  expect_gte(length(countries), 4)
  expect_length(unique(names(countries)), 1)
  expect_length(unique(countries), 1)
})

test_that("each chart chunk makes one chart, and the page's element ids are unique", {
  expect_true(all(vapply(page()$charts, \(chart) length(chart$widgets), 0L) == 1))
  ids <- xml2::xml_attr(xml2::xml_find_all(page_document(), "//*[@id]"), "id")
  expect_identical(ids[duplicated(ids)], character(), label = "duplicated ids")
})

test_that("the calls give a name of the axis for each column, and a label for each button", {
  for (chart in page()$charts) {
    var <- chart$args$var
    n <- switch(chart$fun,
                plan_actual_chart = 2L,
                plan_actual_heatmap = length(eval(formals(page()$env$plan_actual_heatmap)$metrics)),
                length(var))
    # (download_axis_name only says whether the data files start with the axis name)
    for (arg in setdiff(grep("axis_name$", names(chart$args), value = TRUE), "download_axis_name")) {
      expect_identical(length(chart$args[[arg]]), n,
                       label = sprintf("the length of %s at line %d", arg, chart$line))
    }
    expect_true(all(var %in% names(raw_data())), label = paste("the columns at line", chart$line))
    if (length(var) > 1) {
      expect_true(all(nzchar(names(var))) && !anyDuplicated(names(var)),
                  label = paste("the labels of the columns at line", chart$line))
    }
  }
})

test_that("each chart's unit is that of its columns", {
  for (chart in page()$charts) {
    units <- vapply(chart$args$var, \(column) column_meanings[[column]]$unit, "")
    expect_identical(unique(unname(units)), chart$args$unit,
                     label = paste("the unit of the chart at line", chart$line))
  }
})

test_that("every axis name names its column, and none of the chart's other columns", {
  names <- axis_names()
  expect_gt(nrow(names), 50)
  expect_true(all(names$column %in% names(column_meanings)))
  for (i in seq_len(nrow(names))) {
    row <- names[i]
    others <- setdiff(unique(names[chart == row$chart, column]), row$column)
    named <- matches(row$label, column_meanings[[row$column]]$axis)
    wrong <- vapply(others, \(o) matches(row$label, column_meanings[[o]]$axis), NA)
    expect_true(named && !any(wrong),
                label = sprintf("%s, %s, column %s: \"%s\"", row$chart, row$mode, row$column,
                                squish(row$label)))
  }
})

test_that("every axis name says what the chart shows: the values, or which comparison", {
  names <- axis_names()
  expect_setequal(unique(names$mode), intersect(names(mode_meanings), unique(names$mode)))
  for (i in seq_len(nrow(names))) {
    row <- names[i]
    meaning <- mode_meanings[[row$mode]]
    ok <- (is.null(meaning$must) || matches(row$label, meaning$must)) &&
      !matches(row$label, meaning$not)
    expect_true(ok, label = sprintf("%s, %s, column %s: \"%s\"", row$chart, row$mode,
                                    row$column, squish(row$label)))
  }
})

test_that("every axis name has the unit of what it shows", {
  # The values in their unit, the ratios in none, and the differences of percentages
  # in percentage points, those of amounts in the amounts' unit
  names <- axis_names()
  for (i in seq_len(nrow(names))) {
    row <- names[i]
    unit <- column_meanings[[row$column]]$unit
    ratio <- row$mode %in% c("relative", "previous") || row$column == "ratio"
    difference <- grepl("Difference$", row$mode) || row$mode == "waterfall"
    expected <- if (ratio) {
      !matches(row$label, "%|mrd ft|százalékpont")
    } else if (unit == "%") {
      matches(row$label, if (difference) "százalékpont" else "%")
    } else {
      matches(row$label, "\\[mrd ft\\]|, mrd ft\\]")
    }
    expect_true(expected, label = sprintf("%s, %s, column %s: \"%s\"", row$chart, row$mode,
                                          row$column, squish(row$label)))
  }
})

test_that("the real values are in the prices of the year of the data's price indices", {
  names <- axis_names()[startsWith(column, "valuedefl")]
  expect_gt(nrow(names), 0)
  base <- deflator_base_year()
  # The year of the prices that each name says the values are in (as "2025-ös Ft"), NA
  # if it says none
  found <- regexpr("[0-9]{4}(?=-[aeoö]s Ft)", names$label, perl = TRUE)
  year <- rep(NA_integer_, nrow(names))
  year[found > 0] <- as.integer(regmatches(names$label, found))
  # The names of the values and of their differences must say it, those of the ratios
  # needn't (but if they do, the same)
  for (i in seq_len(nrow(names))) {
    row <- names[i]
    ok <- if (row$mode %in% c("value", "relativeDifference", "previousDifference")) {
      isTRUE(year[i] == base)
    } else is.na(year[i]) || isTRUE(year[i] == base)
    expect_true(ok, label = sprintf("%s, %s, column %s: \"%s\"", row$chart, row$mode,
                                    row$column, squish(row$label)))
  }
})

test_that("a chart starts with the name of the axis of the column it plots at first", {
  for (chart in page()$charts) {
    widget <- chart$widgets[[1]]
    found <- unlist(lapply(hook_data(widget), \(data) find_key(data, "axisNames")),
                    recursive = FALSE)
    main <- Filter(\(f) !grepl("modes", f$path), found)
    if (!length(main)) next
    first <- names(main[[1]]$value)[1]
    expect_identical(widget$x$opts$yAxis[[1]]$name, main[[1]]$value[[first]],
                     label = paste("the first name of the y axis of", names(chart$widgets)))
    # Which is the column whose radio button is checked at first, in the page's HTML
    buttons <- page_radios()[group == sub("_chart$", "_var_choice", names(chart$widgets)) &
                               is.na(parents)]
    if (nrow(buttons)) expect_identical(buttons[checked == TRUE, value], first)
  }
})

test_that("every radio button is labelled by what it chooses", {
  # Each once, with those that filter_radio_dependent() only shows for other choices of
  # their parents
  radios <- unique(page_radios()[, .(group, value, label)])
  kinds <- sub(".*_(var_choice|mode_choice|method_choice|display_choice|type_filter|color_choice|scale_filter|classification_filter)$",
               "\\1", radios$group)
  expect_true(all(kinds != radios$group), label = paste(
    "radio buttons whose meaning the test doesn't know:", toString(unique(radios$group[kinds == radios$group]))
  ))
  buttons <- list(
    mode_choice = c(value = "^adott évi érték$", relative = "bázisévhez",
                    previous = "előző évhez"),
    method_choice = c(ratio = "^hányados$", difference = "^különbség$"),
    display_choice = c(bars = "^oszlopdiagram$", waterfall = "^vízesés-diagram$"),
    color_choice = c(category = "^kategória$", year = "^év$")
  )
  for (i in seq_len(nrow(radios))) {
    row <- radios[i]
    kind <- kinds[i]
    ok <- switch(kind,
      var_choice = matches(row$label, column_meanings[[row$value]]$button),
      type_filter = row$label == row$value && row$value %in% levels(raw_data()$typeLabel),
      classification_filter = row$label == row$value &&
        row$value %in% c("Magyar", "Nemzetközi (COFOG)"),
      scale_filter = row$label == row$value,
      matches(row$label, buttons[[kind]][[row$value]])
    )
    expect_true(isTRUE(ok), label = sprintf("%s: %s = \"%s\"", row$group, row$value, row$label))
  }
})

test_that("every title says what the chart shows: the values, or which comparison", {
  for (chart in page()$charts) {
    for (layout in hook_data(chart$widgets[[1]], "kiadas.chartLayout")) {
      label <- paste("the titles of", names(chart$widgets))
      if (!is.null(layout$title)) {
        expect_false(matches(layout$title, "bázisév|előző év"), label = label)
      }
      for (key in names(layout$modes)) {
        title <- layout$modes[[key]]$title
        expect_true(matches(title, if (startsWith(key, "relative")) "bázisév" else "előző év"),
                    label = paste(label, key))
      }
    }
  }
})

test_that("the plans and the actual spending are paired with their labels", {
  charts <- Filter(\(chart) startsWith(chart$fun, "plan_actual"), page()$charts)
  expect_length(charts, 2)
  scatter <- Filter(\(chart) chart$fun == "plan_actual_chart", charts)[[1]]$widgets[[1]]
  expect_true(matches(scatter$x$opts$xAxis[[1]]$name, "^tervezett"))
  expect_true(matches(scatter$x$opts$yAxis[[1]]$name, "^tényleges"))
  labels <- unlist(hook_data(scatter, "kiadas.planActualAxes")[[1]]$labels)
  expect_true(matches(labels[1], "^tervezet") && matches(labels[2], "^tényleges"))
  points <- hook_data(scatter, "kiadas.downloadMenu")[[1]]$points
  headers <- setNames(unlist(points$headers), unlist(points$columns))
  expect_true(matches(headers[["yearchr"]], "^év$"))
  expect_true(matches(headers[["plan"]], "^tervezet") && matches(headers[["actual"]], "^tényleges"))
  heatmap <- Filter(\(chart) chart$fun == "plan_actual_heatmap", charts)[[1]]$widgets[[1]]
  expect_identical(unlist(hook_data(heatmap, "kiadas.categoryHeatmap")[[1]]$planActual), labels)
})

test_that("the waterfall chart reads its display from its buttons, and describes each", {
  charts <- Filter(\(chart) chart$fun == "country_waterfall_chart", page()$charts)
  expect_gt(length(charts), 0)
  for (chart in charts) {
    widget <- chart$widgets[[1]]
    id <- sub("_chart$", "_display_choice", names(chart$widgets))
    label <- paste("the display of", names(chart$widgets))
    expect_identical(hook_data(widget, "kiadas.countryWaterfall")[[1]]$displayId, id,
                     label = label)
    buttons <- page_radios()[group == id]
    expect_setequal(buttons$value, c("bars", "waterfall"))
    first <- chart$args$display %||% eval(formals(page()$env[[chart$fun]])$display)[[1]]
    expect_identical(buttons[checked == TRUE, value], first, label = paste(label, "at first"))
    # The kind of chart in the description, while it shows each (see kiadas.modeData())
    description <- hook_data(widget, "kiadas.chartDescription")[[1]]
    expect_match(description$type, "^Vízesésdiagram", label = label)
    expect_match(description$modes$bars$type, "^Oszlopdiagram", label = label)
    # The files are named after the display too, as the images differ by it
    expect_true(id %in% unlist(hook_data(widget, "kiadas.downloadMenu")[[1]]$choiceId),
                label = label)
  }
})

test_that("the waterfall chart compares the country `to`, which is fixed unless it's chosen", {
  env <- page()$env
  charts <- Filter(\(chart) chart$fun == "country_waterfall_chart", page()$charts)
  expect_gt(length(charts), 0)
  for (chart in charts) {
    arg <- \(name) chart$args[[name]] %||% eval(formals(env[[chart$fun]])[[name]])
    prefix <- sub("_chart$", "", names(chart$widgets))
    label <- paste("the countries of", names(chart$widgets))
    name <- unname(c(env$country_names, env$group_names)[[arg("to")]])
    target <- xml2::xml_find_first(page_document(), sprintf("//*[@id='%s_to']", prefix))
    offered <- xml2::xml_attr(xml2::xml_find_all(
      page_document(), sprintf("//select[@id='%s_from']/option", prefix)
    ), "value")
    # Which the chart and its title read
    expect_identical(hook_data(chart$widgets[[1]], "kiadas.countryWaterfall")[[1]]$toId,
                     paste0(prefix, "_to"), label = label)
    # The title names the one compared with, whichever is chosen (see ablative()), and
    # the country `to` too, if it may be another
    layout <- hook_data(chart$widgets[[1]], "kiadas.chartLayout")[[1]]
    expect_match(layout$title, "{from}", fixed = TRUE, label = label)
    expect_true(all(offered %in% names(layout$titleForms$from)), label = label)
    expect_true(name %in% names(layout$titleForms$to), label = label)
    if (arg("choose_to")) {
      expect_match(layout$title, "{to}", fixed = TRUE, label = label)
      expect_identical(xml2::xml_name(target), "select", label = label)
      expect_true(name %in% offered, label = label)
    } else {
      # Not a control, so the reader can't change it, nor choose it to compare with
      expect_identical(xml2::xml_attr(target, "type"), "hidden", label = label)
      expect_identical(xml2::xml_attr(target, "value"), name, label = label)
      expect_false(name %in% offered, label = label)
    }
  }
})

test_that("the comparisons have the same base year, a year of the data", {
  years <- unlist(lapply(page()$charts, \(chart) chart$args$base_year))
  expect_gt(length(years), 0)
  expect_length(unique(years), 1)
  expect_true(all(years %in% raw_data()[geo == "HU", year]))
})

test_that("the categories that the page names by their labels exist", {
  labels <- levels(raw_data()$nameLabel)
  pattern <- "\"[^\"\n]+ \\(Magyar: [^\"\n]+, COFOG: [^\"\n]+\\)\""
  for (file in c("kiadas.qmd", "charts.R")) {
    text <- paste(readLines(project_file(file), encoding = "UTF-8", warn = FALSE), collapse = "\n")
    named <- gsub("^\"|\"$", "", regmatches(text, gregexpr(pattern, text))[[1]])
    expect_true(all(named %in% labels), label = paste(file, "names", toString(setdiff(named, labels))))
  }
  shown <- unlist(lapply(page()$charts, \(chart) chart$args$shown))
  expect_true(all(shown %in% labels))
})
