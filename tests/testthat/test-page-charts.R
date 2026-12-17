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
# waterfall chart of the differences alone, the differences between two countries (a
# waterfall chart that shows their ratios too names its axes as a contrast chart
# does); in a waterfall chart of two years, their ratios ("years_ratio") or their
# differences ("years_difference"). A pattern the name must match (`must`), and one
# it mustn't (`not`)
mode_meanings <- list(
  value = list(must = NULL, not = "bázisév|előző év|többszörös|eltérés"),
  relative = list(must = "bázisévi érték többszörösében", not = "előző év|eltérés"),
  relativeDifference = list(must = "eltérés a bázisévtől", not = "előző év|többszörös"),
  previous = list(must = "előző évi érték többszörösében", not = "bázisév|eltérés"),
  previousDifference = list(must = "eltérés az előző évtől", not = "bázisév|többszörös"),
  waterfall = list(must = "eltérés az összehasonlítási alaptól",
                   not = "bázisév|előző év|többszörös"),
  years_ratio = list(must = "az összehasonlítási évi érték többszörösében",
                     not = "bázisév|előző év|eltérés|többlet|összehasonlítási alap"),
  years_difference = list(must = "eltérés az összehasonlítási évtől",
                          not = "bázisév|előző év|többszörös|többlet|összehasonlítási alap")
)

# The functions of the waterfall charts (in charts.R), by the code of the render hook
# that draws their columns
waterfall_hooks <- c(country_waterfall_chart = "kiadas.countryWaterfall",
                     year_waterfall_chart = "kiadas.yearWaterfall")

# The functions of the contrast charts (in charts.R), which contrast the values of a
# reference country with those of the others, by a measure chosen with radio buttons
contrast_funs <- c("country_contrast_chart", "country_contrast_heatmap")

# What the axis names of a contrast chart (see contrast_funs) must say of the measure
# of the contrast, besides naming the reference country: a pattern the name must match
# (`must`), one it mustn't (`not`), and the phrase that says what the values are
# relative to (`phrase`), which may have the words of a comparison (as
# "többszörösében" or "eltérés"), so the test of the comparison leaves it out
contrast_meanings <- list(
  ratio = list(must = "az összehasonlítási alap többszörösében", not = "többlet",
               phrase = "az összehasonlítási alap többszörösében"),
  difference = list(must = "többlete.*összehasonlítási alap",
                    not = "összehasonlítási alap többszörös",
                    phrase = "eltérés az összehasonlítási alaptól")
)

# Whether `x` matches the pattern `pattern`, as above
matches <- function(x, pattern) grepl(pattern, squish(x), ignore.case = TRUE, perl = TRUE)

# The value of the argument `name` of the call of the chart `chart` (see page()), or
# else its default
chart_arg <- function(chart, name) {
  chart$args[[name]] %||% eval(formals(page()$env[[chart$fun]])[[name]])
}

# Every axis name of every chart: the names of the y axis by column in the data of its
# render hooks (with the comparison they're for, if any), or for a chart of a single
# column without them, the name of its y axis. A row for each, with the chart's id,
# the function that made it, its unit, the comparison ("value" for the values
# themselves, "waterfall" in a waterfall chart of the differences alone), the column
# and the name; and in a contrast chart, the measure of the contrast (`contrast`, NA in
# the other charts), and the name of the reference country (`reference`), as in a
# waterfall chart that shows the ratios too, whose reference is the country `to`. (The
# hooks of these also have the names of the measure they show at first by themselves.)
# A waterfall chart of two years has no reference country: its measures are its modes
# ("years_" and the measure)
axis_names <- function() cached("axis_names", {
  rbindlist(lapply(page()$charts, \(chart) {
    widget <- chart$widgets[[1]]
    found <- unlist(lapply(hook_data(widget), \(data) find_key(data, "axisNames")),
                    recursive = FALSE)
    rows <- rbindlist(lapply(found, \(f) data.table(
      mode = if (grepl("(^|/)modes/", f$path)) sub(".*modes/([^/]+).*", "\\1", f$path) else "value",
      contrast = if (grepl("(^|/)contrasts/", f$path)) {
        sub(".*contrasts/([^/]+).*", "\\1", f$path)
      } else NA_character_,
      column = names(f$value), label = unlist(f$value)
    )))
    if (!nrow(rows) && length(chart$args$var) == 1 && chart$fun != "plan_actual_chart") {
      rows <- data.table(mode = "value", contrast = NA_character_, column = chart$args$var,
                         label = widget$x$opts$yAxis[[1]]$name)
    }
    if (!nrow(rows)) return(NULL)
    contrasted <- chart$fun %in% contrast_funs || any(!is.na(rows$contrast))
    if (chart$fun == "country_waterfall_chart" && !contrasted) {
      rows[mode == "value", mode := "waterfall"]
    }
    reference <- NA_character_
    if (chart$fun == "year_waterfall_chart") {
      rows[is.na(contrast), contrast := if (contrasted) chart_arg(chart, "contrast")[[1]] else
        "difference"]
      rows[, `:=`(mode = paste0("years_", contrast), contrast = NA_character_)]
    } else if (contrasted) {
      rows[is.na(contrast), contrast := chart_arg(chart, "contrast")[[1]]]
      env <- page()$env
      country <- chart_arg(chart, if (chart$fun %in% contrast_funs) "reference" else "to")
      reference <- unname(c(env$country_names, env$group_names)[[country]])
    }
    unique(rows)[, `:=`(chart = names(chart$widgets), fun = chart$fun, unit = chart$args$unit,
                        reference = reference)]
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
      names <- chart$args[[arg]]
      # A contrast chart has the names for each measure of the contrast, as a waterfall
      # chart that shows the ratios too has those of its axis
      if (chart$fun %in% contrast_funs ||
          (chart$fun %in% names(waterfall_hooks) && is.list(names))) {
        expect_true(is.list(names) && setequal(names(names), names(contrast_meanings)),
                    label = sprintf("the measures of %s at line %d", arg, chart$line))
      } else names <- list(names)
      for (k in seq_along(names)) {
        expect_identical(length(names[[k]]), n,
                         label = sprintf("the length of %s at line %d", arg, chart$line))
      }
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
  expect_true(all(is.na(names$contrast) | names$contrast %in% names(contrast_meanings)))
  for (i in seq_len(nrow(names))) {
    row <- names[i]
    label <- row$label
    described <- sprintf("%s, %s, %s, column %s: \"%s\"", row$chart, row$mode, row$contrast,
                         row$column, squish(row$label))
    # In a contrast chart, the reference and the measure of the contrast, whose phrase
    # then isn't taken for the words of a comparison
    if (!is.na(row$contrast)) {
      contrast <- contrast_meanings[[row$contrast]]
      expect_true(matches(label, row$reference) && matches(label, contrast$must) &&
                    !matches(label, contrast$not), label = described)
      label <- gsub(contrast$phrase, "", squish(label), ignore.case = TRUE)
    }
    meaning <- mode_meanings[[row$mode]]
    ok <- (is.null(meaning$must) || matches(label, meaning$must)) &&
      !matches(label, meaning$not)
    expect_true(ok, label = described)
  }
})

test_that("every axis name has the unit of what it shows", {
  # The values in their unit, the ratios in none, and the differences of percentages
  # in percentage points, those of amounts in the amounts' unit. In a contrast chart,
  # the contrasts by the ratios, and all their comparisons, are ratios, and so are the
  # ratios of the contrasts by the differences, but not their differences
  names <- axis_names()
  for (i in seq_len(nrow(names))) {
    row <- names[i]
    unit <- column_meanings[[row$column]]$unit
    ratio <- row$mode %in% c("relative", "previous", "years_ratio") ||
      row$column == "ratio" || identical(row$contrast, "ratio")
    difference <- grepl("Difference$", row$mode) ||
      row$mode %in% c("waterfall", "years_difference") ||
      identical(row$contrast, "difference")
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
  kinds <- sub(".*_(var_choice|mode_choice|method_choice|contrast_choice|display_choice|type_filter|color_choice|scale_filter|classification_filter)$",
               "\\1", radios$group)
  expect_true(all(kinds != radios$group), label = paste(
    "radio buttons whose meaning the test doesn't know:", toString(unique(radios$group[kinds == radios$group]))
  ))
  buttons <- list(
    mode_choice = c(value = "^adott évi érték$", relative = "bázisévhez",
                    previous = "előző évhez"),
    method_choice = c(ratio = "^hányados$", difference = "^különbség$"),
    contrast_choice = c(ratio = "^hányados$", difference = "^különbség$"),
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

test_that("the waterfall charts read their display from their buttons, and describe each", {
  charts <- Filter(\(chart) chart$fun %in% names(waterfall_hooks), page()$charts)
  expect_setequal(vapply(charts, `[[`, "", "fun"), names(waterfall_hooks))
  for (chart in charts) {
    widget <- chart$widgets[[1]]
    id <- sub("_chart$", "_display_choice", names(chart$widgets))
    label <- paste("the display of", names(chart$widgets))
    expect_identical(hook_data(widget, waterfall_hooks[[chart$fun]])[[1]]$displayId, id,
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

test_that("the waterfall chart of two years compares them in the classification and type chosen", {
  charts <- Filter(\(chart) chart$fun == "year_waterfall_chart", page()$charts)
  expect_gt(length(charts), 0)
  hu <- raw_data()[geo == "HU"]
  type_label <- \(t) as.character(hu[type == t, typeLabel][1])
  # The main groups of each classification, in the order of their codes, by their labels
  # (by which the chart finds their rows) and their names (which label its columns)
  mains <- list(
    Magyar = unique(hu[!is.na(huncode) & huncode == huncodeParent,
                       .(code = huncode, label = as.character(nameLabel), name)]),
    `Nemzetközi (COFOG)` = unique(hu[!is.na(cofog) & cofog == cofogParent,
                                     .(code = cofog, label = as.character(nameLabel), name)])
  )
  mains <- lapply(mains, \(m) m[order(code)])
  for (chart in charts) {
    widget <- chart$widgets[[1]]
    prefix <- sub("_chart$", "", names(chart$widgets))
    label <- paste("the years of", names(chart$widgets))
    data <- hook_data(widget, "kiadas.yearWaterfall")[[1]]
    # The radio buttons of the classification, at first at the Hungarian one, and those
    # of the type of data, which only offer the types that come in the chosen
    # classification (see native_classification in charts.R), at first the plan
    expect_identical(data$classificationId, paste0(prefix, "_classification_filter"))
    expect_identical(data$typeId, paste0(prefix, "_type_filter"))
    classifications <- page_radios()[group == data$classificationId]
    expect_identical(classifications$value, names(mains), label = label)
    expect_identical(classifications[checked == TRUE, value], "Magyar", label = label)
    types <- page_radios()[group == data$typeId & !is.na(parents)]
    expect_identical(types[parents == "Magyar", value],
                     c(type_label("original_plan"), type_label("actual")), label = label)
    expect_identical(types[parents == "Nemzetközi (COFOG)", value],
                     type_label("actual_cofog"), label = label)
    expect_identical(types[parents == "Magyar" & checked == TRUE, value],
                     type_label("original_plan"), label = label)
    # The main groups of each classification
    expect_setequal(names(data$parts), names(mains))
    for (k in names(mains)) {
      expect_identical(unlist(data$parts[[k]]$labels), mains[[k]]$label,
                       label = paste(label, k))
      expect_identical(unlist(data$parts[[k]]$names), mains[[k]]$name,
                       label = paste(label, k))
    }
    # Their values, from the elements of JSON that the charts of the Hungarian
    # categories share (see hu_values() in charts.R), of the columns of the chart
    elements <- xml2::xml_attr(xml2::xml_find_all(
      page_document(), "//script[@type='application/json']"
    ), "id")
    expect_true(all(c(data$rowsId, unlist(data$valuesIds)) %in% elements), label = label)
    expect_setequal(names(data$valuesIds), unname(chart$args$var))
    # At first the last year with a value for every main group of the plan, in the
    # first column, examined, and compared with the one before it
    column <- unname(chart$args$var)[[1]]
    plan <- hu[type == "original_plan" & !is.na(huncode) & huncode == huncodeParent &
                 !is.na(get(column))]
    complete <- sort(plan[, .N, by = yearchr][N == nrow(mains$Magyar), yearchr])
    expect_identical(unlist(data$years), tail(complete, 2), label = label)
    # The sliders of the year examined, then of the year compared with, at first at
    # those years among the complete ones, each with its year beside its name
    sliders <- xml2::xml_find_all(page_document(), sprintf(
      "//input[@type='range'][starts-with(@id, '%s_')]", prefix
    ))
    expect_identical(xml2::xml_attr(sliders, "id"), c(data$toId, data$fromId),
                     label = label)
    for (k in 1:2) {
      year <- unlist(data$years)[[3 - k]]
      expect_identical(xml2::xml_attr(sliders[[k]], "max"),
                       as.character(length(complete) - 1), label = label)
      expect_identical(xml2::xml_attr(sliders[[k]], "value"),
                       as.character(match(year, complete) - 1), label = label)
      name <- xml2::xml_find_first(page_document(), sprintf(
        "//label[@for='%s']", xml2::xml_attr(sliders[[k]], "id")
      ))
      expect_identical(squish(xml2::xml_text(name)),
                       paste(c("Vizsgált év:", "Összehasonlítási év:")[[k]], year),
                       label = label)
    }
    # The title names the two years, whichever are chosen (see year_title_forms()),
    # and ends with the type of data
    layout <- hook_data(widget, "kiadas.chartLayout")[[1]]
    expect_identical(c(layout$mainId, layout$secondId), c(data$fromId, data$toId),
                     label = label)
    expect_identical(layout$endId, data$typeId, label = label)
    expect_match(layout$title, "{from}", fixed = TRUE, label = label)
    expect_match(layout$title, "{to}", fixed = TRUE, label = label)
    expect_setequal(names(layout$titleForms$from), unique(hu$yearchr))
    expect_setequal(names(layout$titleForms$to), unique(hu$yearchr))
  }
})

test_that("the waterfall charts show the ratios too, by the buttons of the measure, as bars only", {
  env <- page()$env
  charts <- Filter(\(chart) {
    chart$fun %in% names(waterfall_hooks) && is.list(chart$args$axis_name)
  }, page()$charts)
  expect_setequal(vapply(charts, `[[`, "", "fun"), names(waterfall_hooks))
  for (chart in charts) {
    widget <- chart$widgets[[1]]
    prefix <- sub("_chart$", "", names(chart$widgets))
    label <- paste("the measures of", names(chart$widgets))
    data <- hook_data(widget, waterfall_hooks[[chart$fun]])[[1]]
    # By its radio buttons, at first at `contrast`, which the data files are also named
    # after
    id <- paste0(prefix, "_contrast_choice")
    expect_identical(data$contrastId, id, label = label)
    buttons <- page_radios()[group == id]
    expect_setequal(buttons$value, names(contrast_meanings))
    first <- chart_arg(chart, "contrast")[[1]]
    expect_identical(buttons[checked == TRUE, value], first, label = label)
    expect_true(id %in% unlist(hook_data(widget, "kiadas.downloadMenu")[[1]]$choiceId),
                label = label)
    # The names of the axis of each measure by column, and those of the measure at first
    # by themselves, which the y axis starts with
    columns <- unname(chart$args$var)
    for (k in names(contrast_meanings)) {
      expect_identical(data$contrasts[[k]]$axisNames,
                       as.list(setNames(chart$args$axis_name[[k]], columns)),
                       label = paste(label, k))
    }
    expect_identical(data$axisNames, data$contrasts[[first]]$axisNames, label = label)
    expect_identical(widget$x$opts$yAxis[[1]]$name, data$axisNames[[columns[[1]]]],
                     label = label)
    # The ratios without a unit, with two decimals, as those of the contrast charts, and
    # the differences in the unit of the differences of the values, with one
    unit <- chart$args$unit
    expect_identical(data$units[c("difference", "ratio")],
                     list(difference = env$difference_unit(unit), ratio = ""), label = label)
    expect_identical(data$digits[c("difference", "ratio")],
                     list(difference = 1L, ratio = 2L), label = label)
    # The buttons of the display follow those of the measure as the page is read (see
    # kiadas.waterfallFilters() in js/filters.js), hidden while the ratios are chosen, so
    # at first, if they're chosen at first
    scripts <- trimws(xml2::xml_text(xml2::xml_find_all(page_document(), "//script")))
    expect_true(sprintf('kiadas.waterfallFilters({contrastId: "%s", displayId: "%s"});',
                        id, data$displayId) %in% scripts, label = label)
    cell <- xml2::xml_parent(xml2::xml_find_first(
      page_document(), sprintf("//fieldset[@id='%s']", data$displayId)
    ))
    expect_identical(!is.na(xml2::xml_attr(cell, "hidden")), first == "ratio", label = label)
    # As the ratios are always shown as bars, the description names those, on a log
    # axis, while it shows them
    description <- hook_data(widget, "kiadas.chartDescription")[[1]]
    expect_named(description$contrasts, "ratio")
    expect_named(description$contrasts$ratio$modes, "bars")
    expect_match(description$contrasts$ratio$modes$bars$type,
                 "^Oszlopdiagram logaritmikus tengellyel", label = label)
  }
})

test_that("the contrast charts contrast the reference with each other country, which alone they list", {
  env <- page()$env
  charts <- Filter(\(chart) chart$fun %in% contrast_funs, page()$charts)
  expect_setequal(vapply(charts, `[[`, "", "fun"), contrast_funs)
  for (chart in charts) {
    widget <- chart$widgets[[1]]
    label <- paste("the contrasts of", names(chart$widgets))
    # Its lines, or the cells of its heatmap
    lines <- chart$fun == "country_contrast_chart"
    drawn <- if (lines) "kiadas.countryLines" else "kiadas.countryHeatmap"
    data <- hook_data(widget, drawn)[[1]]
    countries <- env$country_data(unname(chart$args$var))$countries
    reference <- unname(c(env$country_names, env$group_names)[[chart_arg(chart, "reference")]])
    # Every other country, in the order of the hook, which takes their values from where
    # they are among the countries of the data
    others <- unlist(data$countries)
    expect_setequal(others, setdiff(countries, reference))
    expect_identical(countries[unlist(data$positions) + 1L], others, label = label)
    if (lines) {
      # A line for each, in the order of the legend, and after them a series of no data,
      # which the legend doesn't list, with the line that marks off the ratios at 1 (at
      # first none)
      series <- widget$x$opts$series
      one <- series[[length(series)]]
      expect_identical(one$id, "one", label = label)
      expect_length(one$data, 0)
      expect_length(one$markLine$data, 0)
      expect_identical(vapply(series[-length(series)], `[[`, "", "name"), others, label = label)
      expect_identical(unlist(widget$x$opts$legend$data), others, label = label)
      expect_false(reference %in% names(widget$x$opts$legend$selected), label = label)
    } else {
      # A row for each, from the top, none of them in bold
      expect_identical(unlist(widget$x$opts$yAxis[[1]]$data), others, label = label)
      expect_identical(widget$x$opts$yAxis[[1]]$axisLabel$formatter,
                       "kiadas.highlightLabel(null)", label = label)
    }
    # Contrasted with the values of the reference
    expect_identical(countries[data$reference + 1L], reference, label = label)
    # By the measure of its radio buttons, at first at `contrast`, which the data files
    # are also named after
    buttons <- page_radios()[group == data$contrastId]
    expect_setequal(buttons$value, names(contrast_meanings))
    expect_identical(buttons[checked == TRUE, value], chart_arg(chart, "contrast")[[1]],
                     label = label)
    download <- hook_data(widget, "kiadas.downloadMenu")[[1]]
    expect_true(data$contrastId %in% unlist(download$choiceId), label = label)
    # The ratios without a unit, with two decimals, as the ratios of the comparisons,
    # and the differences in the unit of the differences of the values, with one
    unit <- chart$args$unit
    for (hook in c(drawn, "kiadas.chartDescription")) {
      contrasts <- hook_data(widget, hook)[[1]]$contrasts
      expect_identical(contrasts$ratio[c("unit", "digits")], list(unit = "", digits = 2L),
                       label = paste(label, "in", hook))
      expect_identical(contrasts$difference[c("unit", "digits")],
                       list(unit = env$unit_suffix_for(env$difference_unit(unit)), digits = 1L),
                       label = paste(label, "in", hook))
    }
    expect_identical(download$contrasts$ratio$unit, "", label = label)
    expect_identical(download$contrasts$difference$unit, env$difference_unit(unit),
                     label = label)
    # Its y axis (which in a heatmap tells what the colours show) starts with the names
    # of the measure at first
    first <- chart_arg(chart, "contrast")[[1]]
    expect_identical(widget$x$opts$yAxis[[1]]$name,
                     data$contrasts[[first]]$axisNames[[chart$args$var[[1]]]], label = label)
    ratio <- data$contrasts$ratio
    difference <- data$contrasts$difference
    if (lines) {
      # Which needn't include 0 only for the ratios, and the line of 1 marks off the
      # ratios (and their comparisons, by their ratios), as the x axis does 0 for the
      # differences
      expect_identical(c(ratio$scale, difference$scale), c(TRUE, FALSE), label = label)
      expect_identical(c(ratio$markOne, difference$markOne), c(TRUE, FALSE), label = label)
    } else {
      # The contrasts compare two values, so the cells are always coloured as the
      # comparisons are (see add_country_heatmap()), without the colours of the values
      # themselves: the ratios on the scale of the ratios to the base year, as are
      # their ratios to the base year, but those to the previous year on their own
      # scale, and the differences, and their differences, on a linear scale
      columns <- unname(chart$args$var)
      expect_null(data$colors)
      expect_null(data$scale$stops)
      expect_identical(unlist(data$divergingColors), env$diverging_colors$colors, label = label)
      expect_equal(data$ratioScale$max, env$ratio_scales$base$max, label = label)
      expect_null(ratio$linear)
      expect_null(ratio$ratioScale)
      expect_null(ratio$modes$relative$linear)
      expect_null(ratio$modes$relative$ratioScale)
      if ("previous" %in% names(ratio$modes)) {
        expect_null(ratio$modes$previous$linear)
        expect_equal(ratio$modes$previous$ratioScale$max, env$ratio_scales$previous$max,
                     label = label)
      }
      expect_identical(unlist(difference$linear), columns, label = label)
      for (key in names(difference$modes)) {
        expect_identical(unlist(difference$modes[[key]]$linear), columns,
                         label = paste(label, "compared by", key))
      }
    }
    # Each measure compared by its own method, the ratios by their ratios and the
    # differences by their differences (under the keys of those comparisons), so in
    # its own unit, with its own decimals and y axis; the title names either
    offered <- c(if (!is.null(chart$args$relative_axis_name)) "relative",
                 if (!is.null(chart$args$previous_axis_name)) "previous")
    keys <- list(ratio = offered, difference = paste0(offered, "Difference", recycle0 = TRUE))
    for (hook in c(drawn, "kiadas.chartDescription", "kiadas.downloadMenu")) {
      contrasts <- hook_data(widget, hook)[[1]]$contrasts
      for (k in names(keys)) {
        modes <- contrasts[[k]]$modes
        expect_setequal(names(modes), keys[[k]])
        fields <- intersect(c("unit", "digits", "scale"), names(contrasts[[k]]))
        for (key in names(modes)) {
          expect_identical(modes[[key]][fields], contrasts[[k]][fields],
                           label = paste(label, "in", hook, "compared by", key))
        }
      }
    }
    expect_setequal(names(hook_data(widget, "kiadas.chartLayout")[[1]]$modes), unlist(keys))
    # So the chart has no radio buttons of the method
    expect_null(data$methodId)
    method <- sub("_contrast_choice$", "_method_choice", data$contrastId)
    expect_length(xml2::xml_find_all(page_document(), sprintf("//*[@id='%s']", method)), 0)
  }
})

test_that("the line charts that compare by ratios mark them off at 1, and the others at 0", {
  # Those that switch between the values and comparing them, or contrast them: the
  # series of the line of 1 after their lines, and in each comparison (and each
  # measure of a contrast), whether it's of ratios (see kiadas.markOne() in
  # js/kiadas.js)
  lines <- Filter(\(chart) {
    chart$fun %in% c("category_chart", "country_lines_chart", "country_contrast_chart") &&
      !isTRUE(chart$args$heatmap) && !is.null(chart$args$relative_axis_name)
  }, page()$charts)
  expect_gte(length(lines), 4)
  series_ids <- \(chart) vapply(chart$widgets[[1]]$x$opts$series, \(s) s$id %||% "", "")
  for (chart in lines) {
    label <- names(chart$widgets)
    ids <- series_ids(chart)
    expect_identical(which(ids == "one"), length(ids), label = paste("the line of 1 of", label))
    hook <- if (chart$fun == "category_chart") "kiadas.partLines" else "kiadas.countryLines"
    modes <- find_key(hook_data(chart$widgets[[1]], hook)[[1]], "modes")
    expect_gt(length(modes), 0)
    for (found in modes) {
      for (key in names(found$value)) {
        expect_identical(found$value[[key]]$markOne, !endsWith(key, "Difference"),
                         label = paste(label, found$path, key))
      }
    }
  }
  # And no other chart has the line
  marked <- vapply(lines, `[[`, 0L, "line")
  for (chart in Filter(\(chart) !chart$line %in% marked, page()$charts)) {
    expect_false("one" %in% series_ids(chart),
                 label = paste("the line of 1 of", names(chart$widgets)))
  }
})

test_that("the contrast charts need the names of the axes for each measure, and a reference", {
  h <- page()$env
  names <- list(ratio = "r", difference = "d")
  for (fun in contrast_funs) {
    f <- h[[fun]]
    expect_error(f("prop", "a", "%"), "`axis_name` must be a list", label = fun)
    expect_error(f("prop", list(ratio = "r"), "%"), "`axis_name` must be a list", label = fun)
    expect_error(f("prop", names, "%", base_year = 2025, relative_axis_name = "r"),
                 "`relative_axis_name` must be a list", label = fun)
    expect_error(f("prop", names, "%", base_year = 2025, relative_axis_name = list(ratio = "r")),
                 "`relative_axis_name` must be a list", label = fun)
    expect_error(f("prop", names, "%", reference = "XX"), "reference", label = fun)
    # Each measure is compared by its own method, so there's no other method to name
    expect_error(f("prop", names, "%", base_year = 2025, relative_axis_name = names,
                   difference_axis_name = names),
                 "unused argument", label = fun)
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

test_that("the charts asked to offer the total offer it first, as a whole, and the others don't", {
  env <- page()$env
  doc <- page_document()
  total <- env$total_label
  scripts <- trimws(xml2::xml_text(xml2::xml_find_all(doc, "//script")))
  # The script of the page that has `text`, which must be a single one
  script_with <- \(text) {
    found <- scripts[grepl(text, scripts, fixed = TRUE)]
    if (length(found) != 1) stop("Not a single script with ", text)
    found
  }
  # The data of the element of JSON with the id `id`, and of the one whose id the script
  # `script` gives after `key`
  element <- \(id) {
    jsonlite::fromJSON(xml2::xml_text(xml2::xml_find_first(doc, sprintf("//script[@id='%s']", id))),
                       simplifyVector = FALSE)
  }
  element_of <- \(script, key) {
    element(sub(sprintf('(?s).*%s: "([^"]+)".*', key), "\\1", script, perl = TRUE))
  }
  hu_total <- raw_data()[geo == "HU" & level == "total"]
  # The titles name it by its name (see category_names in charts.R)
  expect_identical(jsonlite::fromJSON(env$category_names$json)[[total]], unique(hu_total$name))
  offering <- 0L
  for (chart in page()$charts) {
    prefix <- sub("_chart$", "", names(chart$widgets))
    label <- paste("the total in", names(chart$widgets))
    offers <- isTRUE(chart$args$total)
    offering <- offering + offers
    if (chart$fun == "category_chart") {
      # Its main group dropdown, by the classification chosen (see
      # filter_select_dependent() in charts.R)
      main <- element_of(script_with(sprintf('id: "%s_main_group_filter"', prefix)), "choices")
      offered <- unlist(main)
      if (!offers) {
        expect_false(total %in% offered, label = label)
        next
      }
      # First in either classification, as a whole, without subgroups
      expect_identical(unname(vapply(main, \(choices) choices[[1]], "")), rep(total, length(main)),
                       label = label)
      expect_identical(sum(offered == total), length(main), label = label)
      sub <- element_of(script_with(sprintf('id: "%s_subgroup_filter"', prefix)), "choices")
      for (k in names(main)) {
        expect_identical(sub[[paste(k, total, sep = "\u001f")]], list("Összes"), label = label)
      }
      # Its rows of each type of data, which the chart draws as lines (see hu_values())
      rows <- element(hook_data(chart$widgets[[1]], "kiadas.categoryData")[[1]]$rowsId)
      expect_identical(lengths(rows$groups[[total]][levels(hu_total$typeLabel)]),
                       c(table(as.character(hu_total$typeLabel))[levels(hu_total$typeLabel)]),
                       label = label)
    } else if (length(xml2::xml_find_all(doc, sprintf("//select[@id='%s_main_group']", prefix)))) {
      # The main group dropdown of a chart of the countries (see country_filters())
      offered <- xml2::xml_attr(xml2::xml_find_all(
        doc, sprintf("//select[@id='%s_main_group']/option", prefix)
      ), "value")
      script <- script_with(sprintf('mainId: "%s_main_group"', prefix))
      if (!offers) {
        expect_false(total %in% offered, label = label)
        expect_false(grepl("total:", script, fixed = TRUE), label = label)
        next
      }
      expect_identical(offered[1], total, label = label)
      expect_identical(sum(offered == total), 1L, label = label)
      expect_identical(element_of(script, "subgroups")[[total]], list("Összes"), label = label)
      # While it's chosen, the radio buttons don't offer the share of the total
      # spending either (see kiadas.countryFilters() in js/filters.js)
      columns <- unname(chart$args$var)
      expect_true(grepl(sprintf("total: %s, totalColumns: %s",
                                jsonlite::toJSON(total, auto_unbox = TRUE),
                                jsonlite::toJSON(intersect(columns, "prop"))),
                        script, fixed = TRUE), label = label)
      # The bars name their series after it (see add_country_bars())
      bars <- hook_data(chart$widgets[[1]], "kiadas.countryBars")
      if (length(bars)) {
        expect_identical(bars[[1]]$names[[total]], unique(hu_total$name), label = label)
      }
    } else {
      expect_false(offers, label = label)
    }
  }
  expect_gt(offering, 0)
})

test_that("only a chart of a single category can offer the total, and not its share of itself", {
  h <- page()$env
  expect_error(h$category_chart("value", "a", "Mrd Ft", stack = TRUE, total = TRUE),
               "single category")
  expect_error(h$category_chart("value", "a", "Mrd Ft", base_year = 2025, total = TRUE),
               "single category")
  for (column in c("prop", "propParent")) {
    expect_error(h$category_chart(column, "a", "%", total = TRUE), "share", label = column)
  }
  expect_error(h$country_filters(list(main = "m", sub = "s", var = "v"),
                                 h$country_data("prop")$categories, "Összes", "prop", NULL,
                                 parts = TRUE, total = TRUE),
               "parts of a whole")
})
