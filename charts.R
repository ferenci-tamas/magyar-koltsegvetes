# The functions that draw the charts of kiadas.qmd (category_chart(),
# year_waterfall_chart(), plan_actual_chart(), plan_actual_heatmap(),
# country_lines_chart(), country_contrast_chart(), country_heatmap(),
# country_contrast_heatmap(), country_chart(), country_stack_chart(),
# country_grouped_chart() and country_waterfall_chart()), and their helpers. They use
# data.table, echarts4r, RawData, HURawData and CategoryPaths, and CountryTable and
# country_groups (see countries.R), so kiadas.qmd sources this after attaching the
# packages and defining the data (category_names, total_label, plan_actual_labels and
# country_names below read the data and CountryTable as soon as this is sourced).
# Their JavaScript is in the files of js/ (see kiadas_dependency)

# The page's own JavaScript, the `kiadas` object that the charts and their filters
# use, in the files of js/: kiadas.js makes it, with what the charts share, and the
# others add the code of their parts to it (each part's R function tells which of
# its functions it calls). They're loaded in the head of the page once, however
# many charts attach them, in this order: kiadas.js and filters.js at once, as the
# scripts of the filters and of defer_chart() use them as the page is read, and the
# others deferred, as the libraries of the charts are (see widget_tags()), since only
# the charts use them, which are only rendered once the page has been read
kiadas_dependency <- htmltools::htmlDependency(
  "kiadas", "1.0", src = normalizePath("js", mustWork = TRUE),
  script = c(list("kiadas.js", "filters.js"),
             lapply(c("layout.js", "download.js", "category.js", "plan-actual.js",
                      "country.js", "waterfall.js"), \(src) list(src = src, defer = NA))),
  all_files = FALSE
)

# The names of the categories of HURawData, by their labels (nameLabel), which the
# titles of the charts end with (see add_chart_layout()): the JSON of an element of
# the page with the id `id`, which all the charts share (see chart_block())
category_names <- local({
  labels <- unique(as.character(HURawData$nameLabel))
  list(id = "kiadas_category_names",
       json = jsonlite::toJSON(
         as.list(setNames(HURawData$name[match(labels, HURawData$nameLabel)], labels)),
         auto_unbox = TRUE
       ))
})

# The label (nameLabel) of the total spending, the rows of the level "total" (see
# data_prepare.R), which have no code in either classification. The charts of a single
# category that offer it (with `total = TRUE`: see category_chart(), country_chart()
# and country_lines_chart()) list it first in their main group dropdown, before the
# main groups, and their subgroup dropdown then only offers "Összes", as it has no
# parts there
total_label <- local({
  label <- unique(as.character(RawData[level == "total", nameLabel]))
  if (length(label) != 1) stop("The data must have a single label of the total spending")
  label
})

# The columns of `var` relative to the total spending (prop), which is 100% of itself
# in every year, as the columns relative to the main group (named ...Parent, like
# propParent) are 100% for the main group as a whole; and the total has no main group
total_var <- function(var) unname(var[var == "prop"])

# The names of the y axis that kiadas.qmd gives the charts of the columns `columns` of
# the data (in their order, whatever their names): those of the values of the columns
# or, with `compared`, of their comparisons with the base year ("base"), with the
# previous year ("previous") or with the year compared with ("year", as in a
# year_waterfall_chart()), by their ratios or, with `difference = TRUE`, by their
# differences. With `contrast = TRUE`, those of Hungary's values contrasted with those
# of the country it's compared with (as in a country_contrast_chart()), by their ratios
# or, with `difference = TRUE`, by their differences, or, with `compared`, of these
# contrasts compared with the base year or with the previous year, by the same method.
# Each name says what the values are, and then, in brackets, what they're measured in
# or against, on a line of its own, as is the price index of the real values. The
# phrases too long for that (the main group's share in the contrasts, the price index
# of the government's consumption) are broken by hand, and the rest of the name runs
# on from their lines
axis_names <- function(columns, compared = NULL, difference = FALSE, contrast = FALSE) {
  if (!is.null(compared) && !isTRUE(compared %in% c("base", "previous", "year"))) {
    stop("`compared` must be \"base\", \"previous\" or \"year\"")
  }
  if (contrast && identical(compared, "year")) {
    stop("The contrasts are compared only with the base year or with the previous year")
  }
  # Of the shares, what they're a percentage of, and what they're in proportion to
  percent <- c(propgdp = "a GDP %-ában", prop = "az összes kiadás %-ában",
               propParent = "a főcsoport kiadásainak %-ában")
  relative <- c(propgdp = "a GDP arányában", prop = "az összes kiadás arányában",
                propParent = "a főcsoport kiadásainak arányában")
  # Of the real values, the price index that converts them, and the year of their
  # prices (that of the price indices of data_prepare.R)
  index <- c(valuedeflGDP = "GDP implicit árindex alapján",
             valuedeflP3S13 = "kormányzat végső fogyasztási kiadásának implicit árindexe alapján",
             valuedeflHICP = "fogyasztói árindex alapján")
  prices <- "Kiadás 2025-ös Ft-ban"
  # The phrases broken by hand: the main group's share in the contrasts, and the price
  # index of the government's consumption, in the names of the real values and in
  # those of their comparisons
  broken_percent <- c(propParent = "a főcsoport kiadásainak\n%-ában")
  broken_relative <- c(propParent = "a főcsoport kiadásainak\narányában")
  broken_index <- c(valuedeflP3S13 = "kormányzat végső fogyasztási kiadásának\nimplicit árindexe alapján")
  broken_compared_index <- c(
    valuedeflP3S13 = "kormányzat végső\nfogyasztási kiadásának implicit árindexe\nalapján"
  )
  # What the values are compared with: a ratio is a multiple of it, and a difference a
  # deviation from it
  multiple <- c(base = "a bázisévi érték", previous = "az előző évi érték",
                year = "az összehasonlítási évi érték")
  from <- c(base = "a bázisévtől", previous = "az előző évtől",
            year = "az összehasonlítási évtől")
  vapply(unname(columns), \(column) {
    if (column %in% names(percent) && !contrast) {
      if (is.null(compared)) {
        paste0("Kiadás [", percent[[column]], "]")
      } else if (difference) {
        paste0("Kiadás ", percent[[column]], "\n[eltérés ", from[[compared]], ", százalékpont]")
      } else {
        paste0("Kiadás ", relative[[column]], "\n[", multiple[[compared]], " többszörösében]")
      }
    } else if (column %in% names(percent)) {
      long <- column %in% names(broken_relative)
      rel <- if (long) broken_relative[[column]] else relative[[column]]
      if (is.null(compared) && difference) {
        paste0("Magyarország többlete ", percent[[column]],
               "\n[eltérés az összehasonlítási alaptól, százalékpont]")
      } else if (is.null(compared)) {
        paste0("Magyarország kiadása ", rel, if (long) " " else "\n",
               "[az összehasonlítási alap többszörösében]")
      } else if (difference) {
        paste0("Magyarország többlete ",
               if (long) paste0(broken_percent[[column]], ", ") else paste0(percent[[column]], ",\n"),
               "az összehasonlítási alaphoz képest\n[eltérés ", from[[compared]], ", százalékpont]")
      } else {
        paste0("Magyarország kiadása ", rel,
               if (long) ", az összehasonlítási alap\ntöbbszörösében " else
                 ",\naz összehasonlítási alap többszörösében\n",
               "[", multiple[[compared]], " többszörösében]")
      }
    } else if (column %in% names(index) && !contrast) {
      if (is.null(compared)) {
        paste0(prices, " [Mrd Ft]\n(",
               if (column %in% names(broken_index)) broken_index[[column]] else index[[column]], ")")
      } else {
        head <- if (difference) prices else "Kiadás reálértékben"
        bracket <- if (difference) {
          paste0("[eltérés ", from[[compared]], ", Mrd Ft]")
        } else paste0("[", multiple[[compared]], " többszörösében]")
        if (column %in% names(broken_compared_index)) {
          paste0(head, " (", broken_compared_index[[column]], ") ", bracket)
        } else paste0(head, "\n(", index[[column]], ")\n", bracket)
      }
    } else if (column == "value" && is.null(compared) && !contrast) {
      "Kiadás [Mrd Ft]"
    } else {
      stop("No name of the axis for the column ", column, if (contrast) " contrasted",
           if (!is.null(compared)) paste0(" compared (", compared, ")"))
    }
  }, "", USE.NAMES = FALSE)
}

# The names of the y axis of the charts that show both the ratios and the differences,
# as the contrast and the waterfall charts take them (see axis_names(), which `...` go
# to): a list of those of the ratios (`ratio`) and of the differences (`difference`)
axis_names_by_measure <- function(...) {
  list(ratio = axis_names(..., difference = FALSE),
       difference = axis_names(..., difference = TRUE))
}

# The ids of the elements of JSON (see json_element()) that the page being knitted
# already has
json_embedded <- new.env()

# A script element of the JSON `json` (a string), with the id `id`: data of a chart
# or of a filter, which it reads with kiadas.json() (see js/kiadas.js), so that the
# browser doesn't parse them until they're first needed. As several charts or filters
# may need the same data, the page only has one copy: the first one that's knitted
# embeds it, and for the others this is NULL, as they read it from there. (So the
# copy comes before them all, which the scripts of the filters need, as they read
# their data as the page is read.) Outside knitting, as when a chunk is run in
# RStudio, each chart is shown on a page of its own, so each embeds it
json_element <- function(id, json) {
  if (isTRUE(getOption("knitr.in.progress"))) {
    if (!is.null(json_embedded[[id]])) return(NULL)
    json_embedded[[id]] <- TRUE
  }
  # So that nothing in the data could end the element early, as a "</script>" would
  # ("<\/" reads the same in JSON)
  htmltools::tags$script(type = "application/json", id = id,
                         htmltools::HTML(gsub("</", "<\\/", json, fixed = TRUE)))
}

# The JSON `json`, which several filters may share: a list of the id of its element,
# made from its hash, so that the same data are in the same element, and the element
# (see json_element())
shared_json <- function(json) {
  id <- paste0("kiadas_data_", digest::digest(as.character(json), algo = "xxhash64",
                                              serialize = FALSE))
  list(id = id, element = json_element(id, json))
}

# `x` split into groups by `f`, as split() splits it, but with the groups in the order
# of their values of `f` sorted by their bytes (as sort(method = "radix") sorts), not
# in the collation of the R session, as split() would: so that the page is the same
# whatever locale renders it. For the keys of the page's JSON, by which the browser
# looks the groups up, so their order only shows in the page's source. The values are
# marked as UTF-8 first, as sort(method = "radix") refuses those that aren't ASCII
# otherwise, and R leaves the strings of the code (as "Összes") unmarked, even where
# its native encoding is UTF-8
split_sorted <- function(x, f) {
  f <- enc2utf8(as.character(f))
  split(x, factor(f, levels = sort(unique(f), method = "radix")))
}

# Radio buttons with the values `choices`, labelled by its names if it has any
# (as in shiny::radioButtons). `compact = TRUE` shows the choices as a group of
# small toggle buttons (stretched to the available width) with a small label and
# no margin below, for placing it next to other filters; `inline` is then ignored
radio_buttons <- function(id, label, choices, selected = choices[[1]], inline = FALSE,
                          compact = FALSE) {
  labels <- if (is.null(names(choices))) choices else names(choices)
  radios <- lapply(seq_along(choices), \(i) {
    input_id <- paste0(id, "_", i)
    input <- htmltools::tags$input(
      class = if (compact) "btn-check" else "form-check-input", type = "radio",
      name = id, id = input_id, value = choices[[i]],
      checked = if (choices[[i]] == selected) NA
    )
    if (compact) {
      # Bootstrap draws the label right after a .btn-check input as its button
      htmltools::tagList(input, htmltools::tags$label(
        class = "btn btn-sm btn-outline-primary", `for` = input_id, labels[[i]]
      ))
    } else {
      htmltools::div(
        class = "form-check", class = if (inline) "form-check-inline", input,
        htmltools::tags$label(class = "form-check-label", `for` = input_id, labels[[i]])
      )
    }
  })
  if (compact) radios <- htmltools::div(class = "btn-group d-flex", radios)
  
  htmltools::tags$fieldset(
    id = id, class = if (!compact) "mb-3",
    htmltools::tags$legend(
      class = "form-label", class = if (compact) "small mb-1" else "fs-6", label
    ),
    radios
  )
}

# A single-choice dropdown (without an "(All)" option) whose choices depend on other
# controls: it only offers the values of `group` occurring in the rows of the data
# frame `data` that match the current choice of each parent control, the radio
# buttons (see radio_buttons() and filter_radio_dependent()) or dropdowns (as this
# one) in `parent_id`, with their grouping variables in `parent_group` (a list if
# there are several). `group` and `parent_group` are formulas, evaluated in `data`,
# or the values themselves. Without parents (the default), it offers the values of
# all rows. Values are offered in their order of appearance, and when the parents
# change, the dropdown keeps its choice if it's still offered, else it falls back to
# `selected`, or to the first value offered. The charts read the choices of their
# controls themselves (see kiadas.categoryData() in js/category.js). `compact = TRUE`
# makes the dropdown and its label smaller, without margin below, as in
# radio_buttons()
filter_select_dependent <- function(id, label, data, group, parent_id = character(),
                                    parent_group = list(), selected = NULL,
                                    compact = FALSE) {
  eval_group <- \(g) {
    as.character(if (inherits(g, "formula")) eval(g[[2]], data, environment(g)) else g)
  }
  if (!is.list(parent_group)) parent_group <- list(parent_group)
  values <- eval_group(group)
  # Joined the same way as the parents' current choices in kiadas.parentKey()
  # (js/filters.js). Without parents, all rows are under the key "all" (not "", which
  # jsonlite would turn into a number)
  parents <- if (length(parent_group)) {
    do.call(paste, c(lapply(parent_group, eval_group), sep = "\u001f"))
  } else rep("all", length(values))
  rows <- split_sorted(seq_along(values), parents)
  # In an element of its own, which other controls may share (see shared_json())
  choices <- shared_json(jsonlite::toJSON(lapply(rows, \(i) unique(values[i]))))

  # Set up at once, as the page is read, so that the dropdown is filled before the
  # charts are rendered (see defer_chart()), which start from its choice
  js <- sprintf(
    "kiadas.filterSelectDependent({choices: %s, selected: %s, id: %s, parents: %s});",
    jsonlite::toJSON(choices$id, auto_unbox = TRUE),
    jsonlite::toJSON(selected, auto_unbox = TRUE, null = "null"),
    jsonlite::toJSON(id, auto_unbox = TRUE),
    jsonlite::toJSON(parent_id)
  )

  htmltools::tagList(
    htmltools::div(
      class = if (!compact) "mb-3",
      htmltools::tags$label(
        class = "form-label", class = if (compact) "small mb-1", `for` = id, label
      ),
      htmltools::tags$select(
        id = id, class = "form-select", class = if (compact) "form-select-sm"
      )
    ),
    choices$element,
    htmltools::tags$script(htmltools::HTML(js))
  )
}

# Radio buttons (see radio_buttons(), which describes `inline` and `compact`) whose
# choices depend on other controls, as those of filter_select_dependent() do (which
# describes `data`, `group`, `parent_id`, `parent_group` and how the choice is kept
# when the parents change): they only offer the values of `group` occurring in the
# rows that match the parents' current choices, in the order of its levels if it's a
# factor, else sorted (text in Hungarian alphabetical order, whatever locale renders
# the page), and show the buttons even if they offer a single value
filter_radio_dependent <- function(id, label, data, group, parent_id, parent_group,
                                   selected = NULL, inline = FALSE, compact = FALSE) {
  eval_group <- \(g) if (inherits(g, "formula")) eval(g[[2]], data, environment(g)) else g
  if (!is.list(parent_group)) parent_group <- list(parent_group)
  values <- eval_group(group)
  lvls <- as.character(
    if (is.factor(values)) {
      levels(droplevels(values))
    } else if (is.character(values)) {
      stringi::stri_sort(unique(values), locale = "hu")
    } else sort(unique(values))
  )
  values <- as.character(values)
  # Joined the same way as the parents' current choices in kiadas.parentKey()
  # (js/filters.js)
  parents <- do.call(paste, c(lapply(parent_group, \(g) as.character(eval_group(g))),
                              sep = "\u001f"))
  fieldsets <- lapply(split_sorted(seq_along(values), parents), \(i) {
    offered <- intersect(lvls, values[i])
    radio_buttons(id, label, offered,
                  selected = if (isTRUE(selected %in% offered)) selected else offered[[1]],
                  inline = inline, compact = compact)
  })

  # Set up at once, as in filter_select_dependent()
  js <- sprintf(
    "kiadas.filterRadioDependent({contents: %s, selected: %s, id: %s, parents: %s});",
    # What goes inside the fieldset (the legend and the buttons) for each choice of
    # the parents
    jsonlite::toJSON(lapply(fieldsets, \(f) as.character(htmltools::tagList(f$children))),
                     auto_unbox = TRUE),
    jsonlite::toJSON(selected, auto_unbox = TRUE, null = "null"),
    jsonlite::toJSON(id, auto_unbox = TRUE),
    jsonlite::toJSON(parent_id)
  )

  htmltools::tagList(
    # The buttons for the parents' first combination of values, until the
    # JavaScript reads their current choices
    fieldsets[[1]],
    htmltools::tags$script(htmltools::HTML(js))
  )
}

# The HTML of the chart `chart` (see htmltools::as.tags()), with the scripts of its
# libraries, htmlwidgets, ECharts and echarts4r's binding, deferred: the browser
# loads them while it reads the page, but only runs them once it has read it, so that
# it shows the page without waiting for ECharts, which is larger than all the rest of
# the page, while only the charts need it, which are only rendered then anyway (see
# kiadas.defer() in js/kiadas.js). Of echarts4r's files, only ECharts itself, without
# its extensions of statistics and data tools, which the charts don't use, and
# without the rest of their folder (maps, themes and other extensions), which would
# otherwise be copied beside the page
widget_tags <- function(chart) {
  tags <- htmltools::as.tags(chart)
  htmltools::htmlDependencies(tags) <- lapply(htmltools::htmlDependencies(tags), \(dep) {
    if (dep$name == "echarts4r") {
      dep$script <- "echarts.min.js"
      dep$all_files <- FALSE
    }
    if (length(dep$script)) {
      dep$script <- lapply(dep$script, \(s) c(if (is.list(s)) s else list(src = s),
                                              defer = NA))
    }
    dep
  })
  tags
}

# Puts `chart` in a box with a download button (a dropdown with the id `id`) over
# its top right corner, whose menu saves the chart as a PNG, a JPG or an SVG, or
# the data it plots, as shown, in an Excel or a CSV file: a column of the x values,
# then the plotted column of each series left by the filters and the legend, headed
# by its name and `unit` (unless it's ""). A heatmap has a column for each of its
# rows instead, of the values its cells are coloured by, headed by the row's name in
# `row_names` (by its value on the y axis). A scatter plot, with `point_columns`,
# has a row for each of its points instead: the name of its series, then the
# columns of the data in `point_columns`, headed by their names (which give the
# units, as `unit` isn't added to them). The images show the whole legend, even
# where the chart scrolls it, and are taller for it. The files are named after the
# title of the chart and, if it has the radio buttons `choice_id` (which choose the
# plotted column, or the type of the axes; or several of them), the chosen ones. With
# `download_axis_name = TRUE`, both data files start with a line of the name of the
# y axis, as shown (in one line). In a chart that switches between the values and
# comparing them (see category_chart()), `modes` has, by the key of each comparison,
# the `unit` (and maybe the `choiceId`) while it shows that (see kiadas.modeData()
# in js/kiadas.js). In a country_contrast_chart() or a country_contrast_heatmap(),
# `contrasts` has, by each measure of the contrast, the `unit` of its values, and
# their `modes`, which take the place of `unit` and `modes` while the chart shows
# that measure (see kiadas.viewData()).
# A chart whose data hook gives the table of its data itself, as a
# country_waterfall_chart() does (see kiadas.showView() in js/kiadas.js), has that
# in the data files instead. The menu's code, kiadas.downloadMenu() in
# js/download.js, puts the Excel file together itself (as a zip of a few XML files),
# so that the page needs no library for it. As the result is no longer a widget (see
# widget_tags()), this comes after everything else done to the chart
add_download_menu <- function(chart, unit, id, choice_id = NULL,
                              download_axis_name = FALSE, row_names = NULL,
                              point_columns = NULL, modes = NULL, contrasts = NULL) {
  chart <- htmlwidgets::onRender(
    chart, "kiadas.downloadMenu",
    data = c(list(unit = unit, menuId = id, choiceId = choice_id,
                  downloadAxisName = download_axis_name, rowNames = row_names,
                  points = if (!is.null(point_columns)) {
                    list(headers = as.list(names(point_columns)),
                         columns = as.list(unname(point_columns)))
                  },
                  modes = modes),
             # Only in a contrast chart, so that the others' data stay as they were
             if (!is.null(contrasts)) list(contrasts = contrasts))
  )
  
  item <- \(format, label) htmltools::tags$li(htmltools::tags$button(
    # Taller than Bootstrap's default, to be easier to tap
    type = "button", class = "dropdown-item py-2", `data-format` = format, label
  ))
  htmltools::div(
    class = "position-relative",
    widget_tags(chart),
    # After the chart, so that it's drawn over it
    htmltools::div(
      id = id, class = "dropdown position-absolute", style = "top: 0; right: 10px",
      htmltools::tags$button(
        type = "button", class = "btn btn-outline-secondary p-0",
        class = "d-flex align-items-center justify-content-center",
        # Of a set size, as the title of the chart is wrapped to clear it, possibly
        # before the font of the icon has loaded
        style = "width: 2.5rem; height: 2.5rem",
        `data-bs-toggle` = "dropdown", `aria-expanded` = "false",
        `aria-label` = "Letöltés", title = "Letöltés",
        htmltools::tags$i(class = "bi bi-download", `aria-hidden` = "true")
      ),
      htmltools::tags$ul(
        class = "dropdown-menu dropdown-menu-end",
        item("png", "Mentés képként (PNG)"),
        item("jpg", "Mentés képként (JPG)"),
        item("svg", "Mentés képként (SVG)"),
        htmltools::tags$li(htmltools::tags$hr(class = "dropdown-divider")),
        item("xlsx", "Adatok letöltése (XLSX)"),
        item("csv", "Adatok letöltése (CSV)")
      )
    )
  )
}

# The filters and the chart of the column `var` of HURawData in "Eredmények", with
# `axis_name` on the y axis and `unit` (unless it's "") after the values in the
# tooltip. The chart has no title if `title` is NULL, else `title` followed by the
# name of the chosen main group and, unless it's "Összes", of the subgroup. If
# `var` has several columns, the chart plots the one chosen with radio buttons
# labelled `var_label`, which offer them by their names (the first one by
# default), and `axis_name` may give a different name for each. With
# `stack = TRUE`, the chart instead shows what the chosen main group is made of, as
# the stacked areas of its subgroups (or, for "Összes", of the main groups), for
# the type of data chosen with radio buttons in place of the subgroup dropdown,
# which only offer the types of data that come in the chosen classification. The
# title then names the main group (unless it's "Összes") and the type, and the
# tooltip only shows the hovered area. With `parts = TRUE` (the default in the
# modes below, which always show parts), the chart shows the same parts, with the
# same controls, as lines, and the tooltip only shows the hovered line. With a
# `base_year` (relative mode), the
# chart shows the same parts, with the same controls, but as lines, each divided
# by its own value in the base year (and missing if that isn't positive), chosen
# with a slider, at first `base_year`. The title then also names the base year,
# and the tooltip only shows the hovered line. With `heatmap = TRUE`, the parts
# (with the same controls, and in relative mode the slider) are instead the rows of
# a heatmap, labelled by their codes (and named in full in the legend and the
# tooltip), with a column for each year, and each cell coloured by its value or, in
# relative mode, by its ratio (see add_category_heatmap()). The heights of the rows
# follow the parts' weights, their shares of the whole's spending in the base year
# or, without one, summed over the years shown: they're proportional to the square
# roots of the weights with `row_scale = "sqrt"`, so that the small parts stay
# readable, or to the weights themselves with "linear". With a `base_year` and
# `relative_axis_name` as well, the chart (as lines, or a heatmap) switches between
# the two, with radio buttons ("Megjelenített érték"): at first it shows the values
# of the parts, as without a base year (with `axis_name`, `title` and `unit`), and
# else their ratios to the base
# year, as in relative mode, without a unit, with `relative_axis_name` on the y axis
# (which may give a different name for each column, as `axis_name`) and
# `relative_title` as the title (by default `title`); the slider of the base year is
# only shown then. With `previous_axis_name` as well, the radio buttons also offer
# the ratios to the previous year (missing where that has no value), with
# `previous_axis_name` on the y axis and `previous_title` as the title (by default
# `title`), with the rows of a heatmap sized as for the values, and the ratios
# coloured from 0.8 to 1.25, as they're mostly much closer to 1. With
# `difference_axis_name` as well, further radio buttons ("Viszonyítás módszere"),
# shown with either comparison, switch between the ratios (at first) and the
# differences (from the base year, or from the previous year), in the unit of the
# values (in percentage points between percentages), with `difference_axis_name` on
# the y axis (by column, as `axis_name`), or `previous_difference_axis_name` for the
# previous year, coloured in a heatmap as the differences of a plan_actual_heatmap()
# are. Showing parts as lines (not stacked), the legend switches on only the parts
# named in `shown` (by their names, as in the legend), if any, at first, and
# whenever other parts are shown (see add_part_legend()). A chart that switches
# shows at first what `display` says: the values ("value"), or their ratios to the
# base year ("relative") or to the previous year ("previous").
# Showing parts (in any mode), the columns of `var` relative to the main group
# (named ...Parent, like propParent) are only offered when a main group is chosen,
# not for "Összes", and the radio buttons are hidden while they offer only one
# column. With `total = TRUE`, a chart of a single category (without parts) also
# offers the total spending (see total_label): first in the main group dropdown of
# either classification, with only "Összes" in the subgroup dropdown, and with a
# line for each type of data, as a category of both classifications has. It's 100% of
# the total spending and has no main group, so `var` can't then have the columns
# relative to either (see total_var()). With
# `download_axis_name = TRUE`, the downloadable CSV and Excel files start with a
# line of the name of the y axis, which tells what the values are (e.g. which
# column is plotted). Each call has its own element ids (made from `id`), so its
# controls only affect its own chart. The chart is only drawn once it comes near
# the viewport, and then shows the rows that the current choices of its controls
# pick (see defer_chart() and add_category_data()). The helpers below make its
# parts
category_chart <- function(var, axis_name, unit, title = NULL, var_label = NULL,
                           stack = FALSE, base_year = NULL, heatmap = FALSE,
                           row_scale = c("sqrt", "linear"), download_axis_name = FALSE,
                           relative_axis_name = NULL, relative_title = title,
                           difference_axis_name = NULL, previous_axis_name = NULL,
                           previous_difference_axis_name = NULL, previous_title = title,
                           shown = NULL, parts = stack || heatmap || !is.null(base_year),
                           display = c("value", "relative", "previous"), total = FALSE,
                           id = paste0(var[[1]], if (stack) "_stack",
                                       if (parts && !stack && !heatmap &&
                                           is.null(base_year)) "_parts",
                                       if (!is.null(base_year)) "_relative",
                                       if (!is.null(relative_axis_name)) "_switch",
                                       if (!is.null(difference_axis_name)) "_difference",
                                       if (!is.null(previous_axis_name)) "_previous",
                                       if (heatmap) "_heatmap",
                                       if (heatmap && row_scale == "linear") "_linear")) {
  # Before `id` is first used, as its default reads it
  row_scale <- match.arg(row_scale)
  display <- match.arg(display)
  relative <- !is.null(base_year)
  # The chart switches between the values and their ratios to the base year
  switchable <- !is.null(relative_axis_name)
  # And between those ratios and the differences from the base year
  differences <- !is.null(difference_axis_name)
  # And it also compares the values with the previous year
  previous <- !is.null(previous_axis_name)
  if (stack && relative) stop("A chart can't be both stacked and relative to a base year")
  if (stack && heatmap) stop("A chart can't be both stacked and a heatmap")
  if (!parts && (stack || heatmap || relative)) {
    stop("A stacked chart, a heatmap or a chart relative to a base year shows parts")
  }
  if (switchable && !relative) {
    stop("Only a chart with a base year can switch between the values and their ratios")
  }
  if (total && parts) {
    stop("Only a chart of a single category can offer the total spending, which isn't ",
         "a part of a whole")
  }
  # The total's share of itself (100% in every year) and of its main group (none)
  if (total && length(c(total_var(var), var[endsWith(var, "Parent")]))) {
    stop("A chart that offers the total spending can't plot its share of itself or of ",
         "a main group")
  }
  comparisons <- chart_comparisons(relative_axis_name, relative_title,
                                   difference_axis_name, previous_axis_name,
                                   previous_difference_axis_name, previous_title, display)
  # The chart shows the ratios to the base year at first: in relative mode, unless
  # it switches, when it shows the values at first
  ratios <- relative && !switchable
  # Showing parts, the columns of `var` relative to the main group (named
  # ...Parent, like propParent), which put each part of "Összes" (a main group)
  # at 100%, so they're only offered when a main group is chosen
  parent_var <- if (parts) var[endsWith(var, "Parent")] else character()
  axis_name <- rep_len(axis_name, length(var))
  ids <- category_ids(id)
  data <- category_data(var, parts, heatmap, total)
  # After the values, in the tooltip and in the description for screen readers
  unit_suffix <- unit_suffix_for(unit)
  # The decimals of the values there: the ratios to the base year need two
  fraction_digits <- if (ratios) 2L else 1L
  row_names <- if (heatmap) heatmap_row_names(data$parts)
  # The description of a heatmap for screen readers, with its rows sized by the
  # weights in the base year (with `base = TRUE`) or summed over the years
  heatmap_type <- \(base) {
    paste("Hőtérkép, a sorok magassága a kategóriák",
          if (base) "bázisévi" else "átlagos",
          if (row_scale == "sqrt") "súlyának négyzetgyökével" else "súlyával",
          "arányos")
  }
  chart <- data_chart(ids$chart, data$years) |>
    add_category_data(ids, data, var, stack, heatmap, base_year, switchable, differences)
  chart <- if (heatmap) {
    # The values are coloured by themselves, the ratios by their ratios, and the
    # differences on a linear scale symmetric around 0. The rows are sized by the
    # parts' spending in the base year, comparing with that, else summed over the
    # years shown
    add_category_heatmap(
      chart, var, axis_name, row_names, unit_suffix, fraction_digits, heatmap_sizes,
      row_scale, data$slots, base_weights = ratios,
      weight_label = if (ratios) "Súlya a bázisévben" else "Átlagos súlya",
      sequential = !ratios, scale_max = if (unit == "%") 100,
      modes = per_comparison(comparisons, \(m, base, difference) {
        c(compared_values(difference, unit),
          list(sequential = FALSE, baseWeights = base,
               weightLabel = if (base) "Súlya a bázisévben" else "Átlagos súlya"),
          comparison_coloring(base, difference, var))
      })
    )
  } else {
    add_category_lines(chart, data, var, axis_name, unit_suffix, fraction_digits, stack)
  }
  chart <- chart |>
    add_chart_frame() |>
    add_chart_description(
      if (heatmap) {
        heatmap_type(ratios)
      } else if (stack) "Halmozott területdiagram" else "Vonaldiagram",
      unit_suffix, fraction_digits, row_names,
      # A heatmap's rows are sized by the weights in the base year only comparing
      # with that
      modes = per_comparison(comparisons, \(m, base, difference) {
        c(compared_values(difference, unit),
          if (heatmap) list(type = heatmap_type(base)))
      })
    ) |>
    add_column_choice(ids, var, axis_name, parent_var, parts, heatmap,
                      per_comparison(comparisons, \(m, ...) rep_len(m$axis, length(var))))
  if (parts && !heatmap) {
    # The y axis of the ratios needn't include 0, as they're compared with 1, which a
    # line marks off (see add_part_lines())
    chart <- add_part_lines(chart, stack, unit, shown,
                            modes = per_comparison(comparisons, \(m, base, difference) {
                              c(compared_values(difference, unit),
                                list(scale = !difference, markOne = !difference))
                            }))
  }
  # The title ends with the base year only when comparing with that
  chart <- add_chart_layout(chart, title, ids, parts, ratios,
                            row_height = if (heatmap) heatmap_sizes$row,
                            min_plot_height = if (heatmap) heatmap_sizes$plot,
                            modes = comparison_layouts(comparisons))

  # The radio buttons that the files of the data are named after: those of the
  # columns, and of the method of the comparison while it's shown (see
  # add_download_menu())
  choice_id <- if (length(var) > 1) ids$var
  chart_block(
    htmltools::tagList(
      data$elements,
      category_filters(ids, data$filter_paths, var, var_label, parent_var, parts, relative,
                       switchable, differences, previous, display)
    ),
    chart, ids, unit, choice_id = choice_id,
    download_axis_name = download_axis_name, row_names = row_names,
    modes = comparison_downloads(comparisons, unit, choice_id, ids$method)
  )
}

# The comparisons that a chart that switches between the values and comparing them
# shows (see category_chart() and country_lines_chart()), by their keys (see
# kiadas.modeData() in js/kiadas.js): with the base year (unless
# `relative_axis_name` is NULL, when the chart doesn't switch, and there are none)
# and, with `previous_axis_name`, with the previous year, each by the ratios and,
# with `difference_axis_name`, by the differences, with the names of the axis
# (`axis`) and the title (`title`) of each. Stops unless the names come together as
# they need to, and the chart can show `display` at first
chart_comparisons <- function(relative_axis_name, relative_title, difference_axis_name,
                              previous_axis_name, previous_difference_axis_name,
                              previous_title, display) {
  switchable <- !is.null(relative_axis_name)
  differences <- !is.null(difference_axis_name)
  previous <- !is.null(previous_axis_name)
  if ((differences || previous) && !switchable) {
    stop("Only a chart that switches between the values and their ratios can show ",
         "the differences, or compare them with the previous year")
  }
  if (!is.null(previous_difference_axis_name) != (previous && differences)) {
    stop("`previous_difference_axis_name` names the axis of the differences from the ",
         "previous year, so it's needed exactly when both are shown")
  }
  if (display != "value" && !switchable) {
    stop("Only a chart that switches can show something else than the values at first")
  }
  if (display == "previous" && !previous) {
    stop("A chart can only show the comparison with the previous year at first if ",
         "it offers it")
  }
  Filter(Negate(is.null), list(
    relative = if (switchable) list(axis = relative_axis_name, title = relative_title),
    relativeDifference = if (differences) {
      list(axis = difference_axis_name, title = relative_title)
    },
    previous = if (previous) list(axis = previous_axis_name, title = previous_title),
    previousDifference = if (previous && differences) {
      list(axis = previous_difference_axis_name, title = previous_title)
    }
  ))
}

# The data that the parts of a chart that switches are given for each of its
# `comparisons` (see chart_comparisons()), which differ from those for the values:
# `f` of the comparison, of whether it's with the base year (`base`), and of whether
# it's by the differences (`difference`). NULL if the chart doesn't switch
per_comparison <- function(comparisons, f) {
  if (length(comparisons)) {
    Map(\(m, key) {
      f(m, base = startsWith(key, "relative"), difference = endsWith(key, "Difference"))
    }, comparisons, names(comparisons))
  }
}

# The data that the parts of a country_contrast_chart() or a
# country_contrast_heatmap() are given for each measure of the contrast in
# `contrasts` (see country_years_setup()), which differ from one to the other: `f` of
# the measure, and of whether it's the differences of the
# values (`difference`) rather than their ratios, by the key of the measure ("ratio"
# or "difference"). NULL without contrasts, as in the other charts
per_contrast <- function(contrasts, f) {
  if (length(contrasts)) {
    Map(\(k, key) f(k, difference = key == "difference"), contrasts, names(contrasts))
  }
}

# The unit of the differences of values in `unit`: the same, but percentage points
# between percentages
difference_unit <- function(unit) if (unit == "%") "százalékpont" else unit

# The unit (as unit_suffix_for() makes it) and the decimals of the values compared,
# in a chart of values in `unit`, with `digits` decimals, that compares them by their
# differences (with `difference = TRUE`) or by their ratios: the ratios have no unit,
# and need two decimals, and the differences are in difference_unit(), with as many
# decimals as the values (one, but two for the ratios of a country_contrast_chart()
# or a country_contrast_heatmap())
compared_values <- function(difference, unit, digits = 1L) {
  if (difference) {
    list(unit = unit_suffix_for(difference_unit(unit)), digits = digits)
  } else list(unit = "", digits = 2L)
}

# The `modes` of add_chart_layout() for the `comparisons` of a chart (see
# chart_comparisons()): their titles, and comparing with the base year, the label
# of the year that the title then ends with
comparison_layouts <- function(comparisons) {
  per_comparison(comparisons, \(m, base, ...) {
    c(list(title = m$title), if (base) list(yearLabel = "bázisév: "))
  })
}

# The `modes` of add_chart_description() for the `comparisons` of a chart of values
# in `unit`, with `digits` decimals (see chart_comparisons()): the unit and the
# decimals of the values compared (see compared_values())
comparison_descriptions <- function(comparisons, unit, digits = 1L) {
  per_comparison(comparisons, \(m, base, difference) {
    compared_values(difference, unit, digits)
  })
}

# The `modes` of add_download_menu() for the `comparisons` of a chart of values in
# `unit` (see chart_comparisons()): the unit of the values compared (see
# compared_values()) and, if it compares them by the differences as well, the radio
# buttons that the files are then named after, those of the column (`choice_id`, if
# any) and of the method of the comparison (`method_id`)
comparison_downloads <- function(comparisons, unit, choice_id, method_id) {
  differences <- any(endsWith(names(comparisons), "Difference"))
  per_comparison(comparisons, \(m, base, difference) {
    c(list(unit = if (difference) difference_unit(unit) else ""),
      if (differences) list(choiceId = as.list(c(choice_id, method_id))))
  })
}

# The ids of the elements of the category_chart() with the id `id`
category_ids <- function(id) {
  list(
    classification = paste0(id, "_classification_filter"),
    main = paste0(id, "_main_group_filter"),
    sub = paste0(id, "_subgroup_filter"),
    type = paste0(id, "_type_filter"),
    var = paste0(id, "_var_choice"),
    mode = paste0(id, "_mode_choice"),
    method = paste0(id, "_method_choice"),
    base = paste0(id, "_base_year"),
    download = paste0(id, "_download"),
    chart = paste0(id, "_chart")
  )
}

# An empty chart with the id `id`, which its data hook draws, with the data that its
# controls pick (see add_category_data() and add_plan_actual_data()), with a category
# axis of the years `years` (unless it's NULL). Hovering the legend highlights
# nothing if the chart had more than hoverLayerThreshold (by default 3000) elements
# when last redrawn, as a chart of many categories might have, with those shown
# before still fading out, so that's raised
data_chart <- function(id, years = NULL) {
  chart <- e_chart(elementId = id, hoverLayerThreshold = 1e6, draw = FALSE)
  if (!is.null(years)) {
    chart$x$opts$xAxis <- list(list(type = "category", data = as.list(years),
                                    boundaryGap = TRUE))
  }
  chart
}

# What follows the values of a chart in its tooltip and in its description for
# screen readers: `unit`, after a space, but not after one if it's a percent sign
# (or if there's no unit)
unit_suffix_for <- function(unit) if (unit %in% c("", "%")) unit else paste0(" ", unit)

# The formatter of a tooltip of values, kiadas.lineTooltip() in js/kiadas.js (which
# describes it): with at most `fraction_digits` decimals, and `unit_suffix` after
# the values. `value`, `title` and `label` are the paths of the properties of the
# points that give their values, the title and their names (as "value.1", the
# second element of a point's data), by default (NULL) the column its series plots,
# its name and the name of its series
line_tooltip <- function(fraction_digits, unit_suffix, value = NULL, title = NULL,
                         label = NULL) {
  cfg <- list(digits = fraction_digits, unit = unit_suffix)
  # Assigning NULL leaves them out
  cfg$value <- value
  cfg$title <- title
  cfg$label <- label
  htmlwidgets::JS(sprintf("kiadas.lineTooltip(%s)", jsonlite::toJSON(cfg, auto_unbox = TRUE)))
}

# The formatter of the labels of a value axis, in Hungarian, with all their decimals
# (see kiadas.axisNumber() in js/kiadas.js)
axis_number_label <- htmlwidgets::JS("kiadas.axisNumber")

# The options of the labels of an axis of categories that set the label of the
# category `highlight` (none if NULL) in bold: the rich text style `highlight`, and
# the formatter that gives it to that label (see kiadas.highlightLabel() in
# js/kiadas.js)
highlight_axis_labels <- function(highlight) {
  list(rich = list(highlight = list(fontWeight = "bold")),
       formatter = htmlwidgets::JS(sprintf(
         "kiadas.highlightLabel(%s)",
         jsonlite::toJSON(highlight, auto_unbox = TRUE, null = "null")
       )))
}

# The sizes in a heatmap (see add_category_heatmap() and add_country_heatmap()), in
# px: the average height of a row, the least height of the plot, and the height of
# the colour scale beside it, from its top. The plot is at least 20px taller than
# the scale, as the name of the x axis is beside its bottom
heatmap_sizes <- list(row = 24, plot = 150, scale = 130)

# The colours of a heatmap coloured by its values themselves (see
# add_country_heatmap(), and add_category_heatmap() with `sequential = TRUE`):
# those of the middles of its pieces (`colors`), along viridis from light (the
# smallest values) to dark (the largest), and those of the bar of its colour scale,
# from the bottom up (`stops`)
sequential_colors <- local({
  colors <- grDevices::hcl.colors(65, "viridis", rev = TRUE)
  list(colors = colors,
       stops = Map(\(offset, color) list(offset = offset, color = color),
                   seq(0, 1, length.out = length(colors)), colors))
})

# The colours of a heatmap coloured by comparisons of the values, their ratios or
# their differences (see add_category_heatmap() and add_country_heatmap()): those of
# the middles of its pieces (`colors`), and those of the bar of its colour scale, from
# the bottom up (`stops`). ColorBrewer's RdBu, from decrease (red) to increase (blue),
# but light grey in the middle (no change), so that it can be told from the cells
# without a value, which are left empty, spread evenly over the scale (of the log2 of
# the ratios, or of the differences: see kiadas.divergingColoring() in js/kiadas.js),
# and blended in the CIELAB colour space, where the lightness changes evenly.
# ECharts' visualMap only maps values linearly, so the cells are coloured by pieces
# 1/64 of the scale wide, too narrow to tell apart, each as its middle (the ones at
# the ends also taking every value beyond)
diverging_colors <- local({
  ramp <- grDevices::colorRamp(c("#b2182b", "#ef8a62", "#fddbc7", "#e0e0e0", "#d1e5f0",
                                 "#67a9cf", "#2166ac"), space = "Lab")
  middles <- seq(-1, 1, by = 1 / 32)
  colors <- grDevices::rgb(ramp((middles + 1) / 2), maxColorValue = 255)
  list(colors = colors,
       stops = Map(\(offset, color) list(offset = offset, color = color),
                   (middles + 1) / 2, colors))
})

# The full names of the categories in `paths` (by their `code` and `nameLabel`), by
# code: a heatmap labels its rows by the codes, so its legend, its tooltip, its
# description for screen readers and its data files name them by these
heatmap_row_names <- function(paths) {
  with(unique(paths[, .(code, nameLabel = as.character(nameLabel))]),
       as.list(setNames(nameLabel, code)))
}

# The classification that each type of data of HURawData comes in, by its type: the
# budget's cash-based data in the Hungarian one, Eurostat's accrual-based data in
# COFOG. The charts of the parts of a whole only show a type of data in its own
# classification, as only there do the parts add up to the whole: the categories
# mapped from the other classification leave gaps
native_classification <- c(original_plan = "Magyar", actual = "Magyar",
                           actual_cofog = "Nemzetközi (COFOG)")

# The data of a category_chart() (see there) of the columns `var` of HURawData: the
# `values` of hu_values(), of `var` and, in a heatmap (with `heatmap = TRUE`), of the
# spending (value), by which its rows are sized; the `years` of the x axis, all
# those of HURawData; the `elements` of JSON that the page needs for them; and the
# rows of the filters (`filter_paths`). Without parts, also the types of data
# (`types`), each a series of the chart, and the filters are on CategoryPaths, with
# `total = TRUE` after a path of the total spending (see total_label) in each
# classification, which CategoryPaths leaves out, as the total has no code: it's
# then a main group of its own, offered first, whose only subgroup is "Összes".
# Showing parts (with `parts = TRUE`), the paths of the parts (`paths`, which the
# filters are on, with "Összes" first), the parts themselves (`parts`), which the
# page has in the element of JSON with the id `parts_id`, and how many parts a whole
# has at most, of a type of data (`slots`), as the chart draws each part shown in a
# slot of its own (see add_category_data())
category_data <- function(var, parts = FALSE, heatmap = FALSE, total = FALSE) {
  values <- hu_values(unique(c(unname(var), if (heatmap) "value")))
  years <- sort(unique(HURawData$yearchr), method = "radix")
  if (!parts) {
    paths <- CategoryPaths
    if (total) {
      paths <- rbind(data.table(classification = unique(CategoryPaths$classification),
                                main = total_label, sub = "Összes"),
                     paths, fill = TRUE)
    }
    return(list(values = values, years = years, elements = values$elements,
                types = levels(droplevels(HURawData$typeLabel)), filter_paths = paths))
  }
  # A row of HURawData in both classifications (e.g. Egészségügy) is a part of a
  # different whole in each, so here a path is a row of HURawData in one
  # classification. The main group dropdown picks the whole: a main group, made up
  # of its subgroups, or "Összes", made up of the main groups. Each type of data
  # only appears in the classification it comes in (see native_classification)
  paths <- CategoryPaths[classification == native_classification[HURawData$type[key]], .(
    classification, main = fifelse(sub == "Összes", "Összes", main),
    typeLabel = HURawData$typeLabel[key], nameLabel, code = node
  )]
  # A part for each category in each classification, in the order of the codes
  # (stacked in that order), with the whole it's a part of (`main`) and its code
  # (unique across the classifications), which labels its row in a heatmap. Its
  # rows are those of its category of the type of data chosen (see
  # kiadas.categoryData() in js/category.js)
  parts <- unique(paths[, .(classification, main, nameLabel, code)])
  parts_json <- shared_json(jsonlite::toJSON(list(
    classification = parts$classification, main = parts$main,
    category = as.character(parts$nameLabel), code = parts$code
  )))
  list(values = values, years = years, paths = paths, parts = parts,
       parts_id = parts_json$id,
       slots = paths[, .(parts = uniqueN(code)), by = .(classification, typeLabel, main)][
         , max(parts)],
       elements = htmltools::tagList(values$elements, parts_json$element),
       # "Összes" first in the dropdown
       filter_paths = paths[order(main != "Összes")])
}

# The values of the columns `columns` of HURawData for the charts of the Hungarian
# categories, which pick the rows they show from them in the browser (see
# kiadas.categoryData() in js/category.js), as echarts4r would embed every row of
# their data in the page, with the names of the columns: in an element of JSON of the
# rows of HURawData, the year of each row (`yearchr`) and, for each category (by its
# nameLabel) and type of data (by its typeLabel), the indices of its rows (from 0, in
# the order of the years: `groups`); and in an element of each column, its values in
# the order of the rows, rounded (see round_for_chart()), NA as null. Charts of the
# same columns share their elements (see shared_json()). The ids of the elements
# (`rows`, and `columns`, by column), and the elements themselves (`elements`)
hu_values <- function(columns) {
  index <- data.table(i = seq_len(nrow(HURawData)) - 1L,
                      category = as.character(HURawData$nameLabel),
                      type = as.character(HURawData$typeLabel))
  groups <- lapply(split(index, by = "category", keep.by = FALSE), \(rows) {
    lapply(split(rows, by = "type", keep.by = FALSE), \(type) type$i)
  })
  rows <- shared_json(jsonlite::toJSON(list(yearchr = HURawData$yearchr, groups = groups)))
  rounded <- round_for_chart(HURawData[, columns, with = FALSE], columns)
  values <- lapply(setNames(columns, columns), \(column) {
    shared_json(jsonlite::toJSON(rounded[[column]], na = "null", digits = 16,
                                 use_signif = TRUE))
  })
  list(rows = rows$id, columns = lapply(values, `[[`, "id"),
       elements = htmltools::tagList(rows$element, lapply(values, `[[`, "element")))
}

# Draws a category_chart() (see there), with the ids `ids` (see category_ids()), with
# the rows of HURawData that its controls pick (see category_data() for `data`): at
# first, and again whenever they change, in the browser (see kiadas.categoryData() in
# js/category.js). Without parts, the rows of the category chosen with the dropdowns
# (the main group itself if the subgroup dropdown is at "Összes"), a dataset for
# each type of data; with parts, those of the parts of the whole chosen, of the type
# of data chosen, each part in a slot of its own. The chart has as many slots as a
# whole has parts at most (`slots` of category_data()), each with a dataset and its
# series, and the parts shown take up the first ones, in their order, with the
# series of each slot named after its part (those of the empty slots after none).
# That's much faster than a series for every part of every whole, mostly empty, as
# ECharts goes through all the series whenever anything changes. Each row has its
# year (`yearchr`) and its values in the columns `var`, rounded (see
# round_for_chart()). In stack mode (with
# `stack = TRUE`), each column is split into its negative part, in a column of its
# name with "_neg" appended, and its positive part, in the column itself, as the two
# are stacked separately (see add_category_lines()): the negative part is missing
# except around the years when it's below 0 (with 0 in the years just before and
# after, so that its area tapers off), as a series of zeros would still draw its line
# along 0. In relative mode (with a `base_year`), the values of each part are divided
# by its value in the base year (missing if that isn't positive), chosen with the
# slider ids$base among the years of the rows shown, at first `base_year`: when the
# controls change, the slider keeps its year if the rows have it, else it moves to
# the nearest year they have. The year is also shown beside the slider, and kept in
# its data-year attribute, for the title, which add_chart_layout() sets after this.
# With `switchable = TRUE`, the values are only divided while the radio buttons
# ids$mode are at "relative", and the slider is only shown then; else the rows are
# drawn as they are, and the view of the chart has no base year (see
# kiadas.showView() in js/kiadas.js), which tells its other parts that it shows the
# values (see kiadas.modeData()). At "previous", the values are instead compared
# with the previous year (missing if it has none), without the slider. With
# `differences = TRUE` as well, the radio buttons ids$method (shown with either
# comparison) choose whether the values are divided by the year they're compared
# with (at "ratio") or less it (at "difference": missing if it has none), and the
# view tells which comparison the chart shows.
# A heatmap (with `heatmap = TRUE`) has the rows of all the slots in a single dataset,
# in the order of the years, each also with the code of its part (`code`) and its
# spending (`spending`, from the column value), which size the rows of the heatmap.
# The other parts of the chart learn which rows are shown from kiadas.onFilter(), so
# this comes before them. (echarts4r doesn't draw the chart, so that it's first drawn
# with its data)
add_category_data <- function(chart, ids, data, var, stack = FALSE, heatmap = FALSE,
                              base_year = NULL, switchable = FALSE,
                              differences = FALSE) {
  columns <- unname(var)
  parts <- !is.null(data$parts)
  dimensions <- c("yearchr", if (heatmap) "code", columns,
                  if (stack) paste0(columns, "_neg"), if (heatmap) "spending")
  chart$x$opts$dataset <- rep(list(list(dimensions = as.list(dimensions))),
                              if (heatmap) 1L else if (parts) data$slots else
                                length(data$types))
  htmlwidgets::onRender(chart, "kiadas.categoryData",
    data = list(
      rowsId = data$values$rows, valuesIds = data$values$columns,
      columns = as.list(columns), types = if (!parts) as.list(data$types),
      partsId = data$parts_id, slots = data$slots,
      classificationId = ids$classification, typeId = if (parts) ids$type,
      mainId = ids$main, subId = if (!parts) ids$sub, stack = stack, heatmap = heatmap,
      baseId = if (!is.null(base_year)) ids$base,
      year = if (!is.null(base_year)) as.character(base_year),
      modeId = if (switchable) ids$mode, methodId = if (differences) ids$method
    ))
}

# Rounds the columns `cols` of the chart data `dt` (see hu_values() and
# plan_actual_data()) by reference, so `dt` must be a copy of HURawData's columns,
# which the page would otherwise have with 16 significant digits: the amounts, which
# HURawData has in million Ft, converted to Mrd Ft, as the charts show them, and
# rounded to 4 decimals, the precision of the source data (0.1 million Ft), so they
# stay exact, and the percentages to 6 significant digits rather than to a number of
# decimals, so that their ratios to the base year (in relative mode) stay exact
# enough even for the smallest categories. The tooltips and the axes show fewer
# digits anyway: only the downloaded data files show the difference. Other
# columns are left as they are
round_for_chart <- function(dt, cols) {
  mrd <- intersect(cols, c("value", "valuedeflGDP", "valuedeflP3S13", "valuedeflHICP"))
  pct <- intersect(cols, c("prop", "propParent", "propgdp"))
  if (length(mrd)) dt[, (mrd) := lapply(.SD, \(x) round(x / 1000, 4)), .SDcols = mrd]
  if (length(pct)) dt[, (pct) := lapply(.SD, signif, 6), .SDcols = pct]
  dt
}

# The row of the filters of a chart, of the cells `...` (see filter_cell()), which
# share it on wide screens, but as the cells of the dropdowns and the sliders are at
# least 20rem wide, on narrower screens they wrap onto rows of their own. (A
# Bootstrap .row would overflow, as Quarto sets overflow-x: auto on the cell output)
filter_row <- function(...) {
  htmltools::div(
    class = "d-flex flex-wrap align-items-end row-gap-2 mb-3",
    # Not Bootstrap's column-gap-3: Quarto mistakes any class starting with
    # "column-" for a layout class like column-page, and turns the section into a
    # grid that confines its content to the narrower body column
    style = "column-gap: 1rem",
    ...
  )
}

# A cell of a row of filters (see filter_row()), with the attributes and the
# contents `...`: of radio buttons, as wide as they are, but the full width of a
# phone, where it's alone in its row, or with `wide = TRUE`, of a dropdown or a
# slider, which takes up the room left, at least `width` wide
filter_cell <- function(..., wide = FALSE, width = "20rem") {
  if (wide) {
    htmltools::div(style = paste("flex: 1 1", width), ...)
  } else {
    htmltools::div(class = "flex-grow-1 flex-md-grow-0", ...)
  }
}

# The filters of a category_chart() (see there) of the columns `var`, with the ids
# `ids` (see category_ids()), on the rows of `paths` (`filter_paths` of
# category_data()), in a row (see filter_row()). With `switchable = TRUE`, radio
# buttons switch between the values and their ratios to the base year (the values
# at first), and the slider of the base year is hidden
# while the values are shown (see add_category_data()). The radio buttons of the
# columns are then there even for a single column, hidden, as add_column_choice()
# names the axis for the chosen one. With `previous = TRUE` as well, they also offer
# the comparison with the previous year, without the slider. With
# `differences = TRUE` as well, further radio buttons, shown with either comparison,
# switch between the ratios (at first) and the differences. At first, the radio
# buttons are at `display`, and the controls are shown as fits that (as they are
# when the chart is drawn: see add_category_data())
category_filters <- function(ids, paths, var, var_label, parent_var,
                             parts = FALSE, relative = FALSE, switchable = FALSE,
                             differences = FALSE, previous = FALSE, display = "value") {
  filter_row(
    filter_cell(
      radio_buttons(
        id = ids$classification,
        label = "Osztályozás:",
        choices = stringi::stri_sort(unique(paths$classification), locale = "hu"),
        selected = "Magyar",
        compact = TRUE
      )
    ),
    if (parts) filter_cell(
      # Before the main group dropdown, so that when the classification changes,
      # this is updated first, and the dropdown never looks for the main groups of
      # a type that the new classification doesn't have (which would lose its
      # choice)
      filter_radio_dependent(
        id = ids$type,
        label = "Adat:",
        data = paths,
        group = ~typeLabel,
        parent_id = ids$classification,
        parent_group = ~classification,
        selected = "Tervezet (pénzforgalmi)",
        compact = TRUE
      )
    ),
    filter_cell(
      wide = TRUE,
      filter_select_dependent(
        id = ids$main,
        label = "Főcsoport:",
        data = paths,
        group = ~main,
        # Showing parts, only the main groups with subgroups of the chosen type
        parent_id = if (parts) c(ids$classification, ids$type) else ids$classification,
        parent_group = if (parts) list(~classification, ~typeLabel) else ~classification,
        selected = if (parts) "Összes" else "Egészségügy (Magyar: F05, COFOG: GF07)",
        compact = TRUE
      )
    ),
    if (!parts) filter_cell(
      wide = TRUE,
      filter_select_dependent(
        id = ids$sub,
        label = "Csoport:",
        data = paths,
        group = ~sub,
        parent_id = c(ids$classification, ids$main),
        parent_group = list(~classification, ~main),
        selected = "Összes",
        compact = TRUE
      )
    ),
    if (length(var) > 1 || switchable) filter_cell(
      # While the buttons offer only one column, as they may at first, for
      # "Összes" (see add_column_choice())
      hidden = if (length(setdiff(var, parent_var)) < 2) NA,
      radio_buttons(id = ids$var, label = var_label, choices = var, compact = TRUE)
    ),
    comparison_filters(ids, relative, switchable, differences, previous, display)
  )
}

# The controls of comparing the values of a chart with those of a base year (see
# category_chart() and country_lines_chart()), with the ids `ids` (`mode`, `method`
# and `base`, as category_ids() names them), for the row of its filters (see
# category_filters()). With `relative = TRUE`, the slider of the base year, with
# the year chosen beside it, which the chart fills in, as it does the years offered
# (see add_category_data() and add_country_years(), whose hooks set the controls up
# with kiadas.comparison() in js/kiadas.js). With `switchable = TRUE`,
# radio buttons switch between the values and comparing them with the base year (and
# with `previous = TRUE`, also with the previous year), at first at `display`, and
# the slider is only shown while comparing with the base year. With
# `differences = TRUE` as well, further radio buttons, shown with either comparison,
# switch between the ratios (at first) and the differences
comparison_filters <- function(ids, relative = FALSE, switchable = FALSE,
                               differences = FALSE, previous = FALSE,
                               display = "value") {
  htmltools::tagList(
    if (switchable) filter_cell(
      radio_buttons(id = ids$mode, label = "Megjelenített érték:",
                    choices = c("Adott évi érték" = "value",
                                "Viszonyítás bázisévhez" = "relative",
                                if (previous) {
                                  c("Viszonyítás az előző évhez" = "previous")
                                }),
                    selected = display, compact = TRUE)
    ),
    if (differences) filter_cell(
      hidden = if (display == "value") NA,
      radio_buttons(id = ids$method, label = "Viszonyítás módszere:",
                    choices = c("Hányados" = "ratio", "Különbség" = "difference"),
                    compact = TRUE)
    ),
    if (relative) filter_cell(
      wide = TRUE,
      hidden = if (switchable && display != "relative") NA,
      htmltools::tags$label(
        class = "form-label small mb-1", `for` = ids$base, "Bázisév: ",
        # The chosen year, filled in by the chart, which also gives it to screen
        # readers as the value of the slider
        htmltools::tags$span(id = paste0(ids$base, "_value"), `aria-hidden` = "true")
      ),
      # Its value is the position of the year among those offered
      htmltools::tags$input(type = "range", class = "form-range", id = ids$base,
                            min = 0, max = 0, step = 1, value = 0)
    )
  )
}

# The lines of a category_chart() (see there) of the column var[[1]] (the one
# plotted at first) or, with `stack = TRUE`, its stacked areas, with
# `axis_name[[1]]` on the y axis, and a tooltip of the values in the hovered year,
# followed by `unit_suffix`, with at most `fraction_digits` decimals: a series for
# each type of data, named after it, or showing parts, for each slot (see
# add_category_data()), which is named after the part it shows as it's drawn (see
# category_data() for `data`), each of the dataset of its rows. In stack mode, the
# columns with "_neg" appended to their names have the negative parts
add_category_lines <- function(chart, data, var, axis_name, unit_suffix, fraction_digits,
                               stack = FALSE) {
  column <- var[[1]]
  parts <- !is.null(data$parts)
  n <- if (parts) data$slots else length(data$types)
  # The series of a slot have ids, by which the data hook renames them: ECharts would
  # merge a renamed series into the one that has its name already, if any, rather than
  # into the one at its place. In stack mode, "-" ends the id of the series of the
  # negative part, and "+" that of the positive part
  series <- \(k, y, sign = "", ...) c(
    list(datasetIndex = k - 1L, encode = list(x = "yearchr", y = y)),
    if (parts) list(id = paste0("slot", k - 1L, sign)) else list(name = data$types[[k]]),
    list(type = "line", coordinateSystem = "cartesian2d", xAxisIndex = 0L,
         yAxisIndex = 0L, emphasis = list(focus = "series"), ...)
  )
  chart$x$opts$series <- if (stack) {
    # Each part (in its slot) as two series, of its negative and of its positive
    # parts, each stacked only on the series of the same sign, so the negative parts
    # go below 0 and the positive ones above. (ECharts' default would stack a value
    # on the values of its sign, which draws a category that is negative in a year
    # as an area diving from its place in the stack to below 0 and back, and stacks a
    # 0 on the negative values if no category before it is positive in that year.)
    # The series of the negative parts come first, with a symbol only where the
    # part is below 0, not at the zeros around it. triggerLineEvent: hovering an
    # area, not only its points, tells which one it is, for the tooltip
    c(lapply(seq_len(n), \(k) series(
        k, paste0(column, "_neg"), "-", areaStyle = list(), stack = "total",
        stackStrategy = "negative", triggerLineEvent = TRUE,
        symbolSize = htmlwidgets::JS("kiadas.negativeSymbolSize")
      )),
      lapply(seq_len(n), \(k) series(
        k, column, "+", areaStyle = list(), stack = "total", stackStrategy = "positive",
        triggerLineEvent = TRUE
      )))
  } else {
    # Showing parts, as above, hovering a line, not only its points, tells which one
    # it is, for the tooltip, which only shows that one
    lapply(seq_len(n), \(k) series(k, column, triggerLineEvent = parts))
  }
  # Showing parts, the legend lists those shown (see add_part_legend())
  chart$x$opts$legend <- list(data = if (parts) list() else as.list(data$types))
  chart |>
    # On phones, the tooltip is often wider than the room beside the finger, or
    # even than the chart (with the long names of the categories), and ECharts
    # would then push it partly off the screen. So it's kept within the chart, and
    # its lines wrap if it's still too wide (but not within a value and its unit).
    # The tooltip of the legend, with the names cut short there, does the same
    e_tooltip(trigger = "axis", confine = TRUE, extraCssText = "white-space: normal;",
              formatter = line_tooltip(fraction_digits, unit_suffix)) |>
    e_y_axis(name = axis_name[[1]],
             axisLabel = list(formatter = axis_number_label))
}

# The colour scale of the ratios in a heatmap (see add_category_heatmap()), from
# 1/`max` to `max` on a log scale, so that a ratio and its inverse are as strongly
# coloured: `max`, and the labels of the 5 values `ticks` (from the smallest), each
# at its place on the scale, as a fraction of its height (`ticks`), the ends as "≤"
# and "≥" them, as the ratios beyond take the colours at the ends
ratio_scale <- function(max, ticks) {
  number <- \(x) sub(".", ",", as.character(x), fixed = TRUE)
  list(max = max,
       ticks = Map(\(position, label) list(position = position, label = label),
                   (log2(ticks) / log2(max) + 1) / 2,
                   c(paste("\u2264", number(ticks[1])), number(ticks[2:4]),
                     paste("\u2265", number(ticks[5])))))
}

# The colour scales of the ratios in a heatmap (see ratio_scale()): of the ratios to
# the base year, from 1/2 to 2, labelled at 1/2, 0.8, 1, 1.25 and 2 (symmetric around
# 1 on the log scale, as 0.8 = 1/1.25), and of those to the previous year, which are
# mostly much closer to 1, from 0.8 to 1.25, so that the usual changes aren't barely
# tinted
ratio_scales <- list(base = ratio_scale(2, c(0.5, 0.8, 1, 1.25, 2)),
                     previous = ratio_scale(1.25, c(0.8, 0.9, 1, 1.1, 1.25)))

# How a heatmap that switches between the values and comparing them colours its
# cells while it compares them with the base year (with `base = TRUE`) or with the
# previous year, by their differences (with `difference = TRUE`) or by their ratios,
# as the data of its render hook that differ then (see kiadas.modeData() in
# js/kiadas.js; add_category_heatmap() and add_country_heatmap() colour the ratios to
# the base year by default): the differences of the columns `columns` on a linear
# scale (`linear`), and the ratios to the previous year on their own scale
# (`ratioScale`: see ratio_scales)
comparison_coloring <- function(base, difference, columns) {
  c(if (difference) list(linear = as.list(unname(columns))),
    if (!base && !difference) list(ratioScale = ratio_scales$previous))
}

# The heatmap of a category_chart() or a plan_actual_heatmap() (see there), of the
# dataset of the rows shown (see add_category_data() and add_plan_actual_data()): a
# row for each part shown, labelled by its code (in the column `code`), from the top
# in the order of the codes, with a height that follows its weight, its share of the
# whole's spending (in the column `spending`) in the base year or, with
# `base_weights = FALSE`, summed over the years shown (proportional to the weight's
# square root with `row_scale = "sqrt"`, or to the weight itself with "linear": see
# relayout() in js/category.js), a column for each year from the first to the last
# shown, and the cells coloured by the column var[[1]] (or that chosen with
# add_column_choice()), with `axis_name[[1]]` on the y axis, as it tells what the
# colours show. The colours of a ratio (as relative to the base year) run
# continuously on a log scale, so that halving looks as strong as doubling, from red
# at 1/2 through light grey at 1 (no change) to blue at 2 (see diverging_colors), and
# the ratios beyond take the colours at the ends: over a wider range, most ratios
# would be barely tinted. The colour scale beside the plot is `sizes$scale` px tall,
# labelled as ratio_scales$base says. The columns in `linear` (as differences) are
# coloured in the same colours on a linear scale symmetric around 0 instead (see
# kiadas.divergingColoring() in js/kiadas.js). With
# `sequential = TRUE`, all the columns are coloured by the values themselves
# instead, as in add_country_heatmap() (see there): along viridis from light (the
# smallest) to dark (the largest), on a linear scale from the 5th to the 95th
# percentile of the values shown, widened to the 5 ticks of the colour scale, which
# go no further than `scale_max` (unless it's NULL), as there with `unit = "%"`. In a
# chart that switches between the values and comparing them (see category_chart()),
# `modes` has, by the key of each comparison, the data of the render hook that
# differ while it shows that (see kiadas.modeData() in js/kiadas.js): their unit and
# decimals (`unit` and `digits`), how they're coloured (`sequential`, and `linear`,
# the columns on the linear scale, and `ratioScale`, a narrower scale of the ratios
# made by ratio_scale()), and how the rows are sized (`baseWeights`) and their
# weights called (`weightLabel`).
# As the y axis only shows the codes, the legend lists the full names of the rows shown,
# `row_names` (by code), of which there are `slots` at most (see the legend below),
# and so does the tooltip, with the year and the value of the hovered cell,
# followed by `unit_suffix`, with at most `fraction_digits` decimals or, with
# `plan_actual` (the names of the plan and the actual spending), with what the
# tooltip of a plan_actual_chart() shows of a point (see kiadas.planActualTooltip()),
# from the columns `plan` and `actual`, with the same unit and decimals; and then
# with the weight of the row, as `weight_label` says. `sizes` also gives the average
# height of a row (`row`) and the least height of the plot (`plot`), in px, as
# add_chart_layout() lays it out
add_category_heatmap <- function(chart, var, axis_name, row_names, unit_suffix,
                                 fraction_digits, sizes, row_scale, slots,
                                 linear = character(), base_weights = TRUE,
                                 weight_label = "Súlya a bázisévben",
                                 plan_actual = NULL, sequential = FALSE,
                                 scale_max = NULL, modes = NULL) {
  # The visualMap's own legend can't label a gradient between its ends, so it's
  # hidden, and the colour scale drawn by hand
  scale <- list(height = sizes$scale, stops = diverging_colors$stops)

  # A cell for each row of the dataset, set up as a heatmap, but drawn by hand, as a
  # custom series (see renderItem() in js/category.js), as the rows of a heatmap are
  # all equally tall. The legend lists series without data, without icons, so one
  # name in each line, so that it's clear where one ends and the next one starts:
  # one for each row shown, as many as there may be (`slots`), which are named after
  # the rows by their ids as they're laid out (see relayout() in js/category.js), and
  # the others after none. (Rather than one for each name, which ECharts would go
  # through whenever anything changes.) Its names can be switched off, as ECharts makes
  # the items of a legend ignore the mouse otherwise, but they're switched back on at
  # once (see js/category.js)
  chart$x$opts$series <- c(
    list(list(
      datasetIndex = 0L, encode = list(x = "yearchr", y = "code", value = var[[1]]),
      type = "custom", coordinateSystem = "cartesian2d",
      # So that it can be updated by itself (see add_column_choice())
      id = "heatmap",
      # Nothing to draw until the rows are laid out
      renderItem = htmlwidgets::JS("function() { return null; }")
    )),
    lapply(seq_len(slots), \(k) {
      list(id = paste0("legend", k - 1L), name = " ", type = "line", data = list())
    })
  )
  chart$x$opts$legend <- list(data = list(), orient = "vertical", icon = "none",
                              itemWidth = 0)
  # Its pieces are set by restyle() (in js/category.js), before any cell is drawn
  chart$x$opts$visualMap <- list(list(
    type = "piecewise", show = FALSE, seriesIndex = 0, dimension = var[[1]]
  ))
  # The rows take up their weights' shares of the y axis, from 0 at the top to 1 at
  # the bottom, labelled with their codes instead of numbers (see relayout() in
  # js/category.js). Its name starts above the rows: centred on the axis, as in the
  # other modes, it would push the plot to the right on phones (ECharts keeps it
  # within the chart). Its lines too wide for the room beside the plot are broken
  # (see add_chart_layout())
  chart$x$opts$yAxis <- list(list(
    type = "value", min = 0, max = 1, inverse = TRUE, name = axis_name[[1]],
    nameLocation = "start", nameTextStyle = list(align = "left"),
    axisLine = list(show = FALSE), axisTick = list(show = FALSE),
    splitLine = list(show = FALSE), axisLabel = list(customValues = list())
  ))

  chart |>
    # Room on the left for the codes
    e_grid(left = 60) |>
    # Kept within the chart, with its lines wrapped, as the tooltip of the lines
    e_tooltip(trigger = "item", confine = TRUE, extraCssText = "white-space: normal;") |>
    # The cells line the axes, which would only show beside the empty ones. (Not
    # at the 0 of the y axis, which is at the top)
    e_x_axis(axisLine = list(show = FALSE, onZero = FALSE)) |>
    htmlwidgets::onRender("kiadas.categoryHeatmap",
      data = list(codes = as.list(names(row_names)), names = row_names, slots = slots,
                  unit = unit_suffix, digits = fraction_digits, scale = scale,
                  sizes = sizes, rowScale = row_scale,
                  colors = as.list(diverging_colors$colors),
                  columns = as.list(unname(var)), linear = as.list(linear),
                  baseWeights = base_weights, weightLabel = weight_label,
                  planActual = if (!is.null(plan_actual)) as.list(plan_actual),
                  # The colours of the values themselves, and of the bar of their
                  # scale, whose ticks restyle() sets, as they depend on the values
                  sequential = sequential,
                  sequentialColors = if (sequential) as.list(sequential_colors$colors),
                  sequentialStops = if (sequential) sequential_colors$stops,
                  scaleMax = scale_max,
                  ratioScale = ratio_scales$base, modes = modes))
}

# The credit below a category_chart() or a plan_actual_chart() and the x axis,
# named `x_name` (by default as the axis of the years)
add_chart_frame <- function(chart, x_name = "Év") {
  chart <- chart |>
    e_title(subtext = "Ferenci Tamás (medstat.hu)", bottom = 0, right = 10,
            sublink = "https://www.medstat.hu/", subtarget = "blank") |>
    # The first and last years (or values) are always labelled, not only when
    # ECharts' step between labels happens to land on them. A label that would
    # collide with them is hidden instead (with hideOverlap, also one that would
    # come within a few pixels)
    e_x_axis(name = x_name,
             axisLabel = list(showMinLabel = TRUE, showMaxLabel = TRUE,
                              hideOverlap = TRUE))
  # ECharts shows the tooltip where it last was (at first, the middle of the chart)
  # before moving it into place, so it may stick out of the chart for a moment,
  # which is enough for phones to widen the page, and leave it widened. The chart
  # clips it, which hides nothing, as the tooltip always ends up within the chart
  htmlwidgets::onRender(chart, "function(el) { el.style.overflow = 'hidden'; }")
}

# For screen readers, a category_chart() or a plan_actual_chart() (see there) is
# an image, described by its title, its axes and the values shown, formatted as in
# the tooltip (with `unit_suffix` and at most `fraction_digits` decimals, each either
# one for all the values, or a list of one for each column, by column). `type`
# names the kind of chart (or, as a list, the kind for each type of the x axis, as
# a scatter plot's axes may be linear or logarithmic). A heatmap's values are
# listed by row, under the rows' names in `row_names` (by their values on the y
# axis), and its y axis is said to show `rows_name`. A scatter plot's, with
# `points`, are listed by point, under the name of its series: each labelled by
# its column points$label in the data, with its values on the x and the y axis,
# named points$x and points$y. (ECharts' own description, with e_aria(), would be
# in English and list every column of the data, for every series, even the ones
# filtered out.) In a chart that switches between the values and comparing them
# (see category_chart()), `modes` has, by the key of each comparison, the `type`,
# `unit` and `digits` while it shows that (see kiadas.modeData() in js/kiadas.js);
# in a country_waterfall_chart(), which switches between a waterfall and bars, the
# `type` of the bars, by "bars". In a country_contrast_chart() or a
# country_contrast_heatmap(), `contrasts` has, by each measure of the contrast, the
# `unit` and the `digits` of its values, and their `modes`, which take the place of
# those while it shows that measure (see kiadas.viewData()); in a
# country_waterfall_chart() that shows the ratios too, by "ratio", the `modes` of
# their bars. A chart whose data hook describes its values
# itself, as a country_waterfall_chart() does (see kiadas.showView() in
# js/kiadas.js), has that description of them instead
add_chart_description <- function(chart, type, unit_suffix, fraction_digits,
                                  row_names = NULL, points = NULL,
                                  rows_name = "kategóriák", modes = NULL,
                                  contrasts = NULL) {
  chart |>
    htmlwidgets::onRender("kiadas.chartDescription",
      data = c(list(type = type, unit = unit_suffix, digits = fraction_digits,
                    rowNames = row_names, points = points, rowsName = rows_name,
                    modes = modes),
               # Only in a contrast chart, as in add_download_menu()
               if (!is.null(contrasts)) list(contrasts = contrasts)))
}

# With several columns in `var`, a category_chart() (see there) plots the one
# chosen with its radio buttons (see category_ids() for `ids`), with its name in
# `axis_name` on the y axis. `parent_var` are the columns relative to the main
# group, which can't be chosen while it's "Összes", showing `parts`. A heatmap
# colours its cells by the chosen column. In a chart that switches between the
# values and comparing them (see category_chart()), even with a single column, the
# axis is named by `mode_axis_names` (by the key of each comparison, the names by
# column, as `axis_name`) while it shows a comparison (see kiadas.modeData() in
# js/kiadas.js)
add_column_choice <- function(chart, ids, var, axis_name, parent_var, parts = FALSE,
                              heatmap = FALSE, mode_axis_names = NULL) {
  if (length(var) > 1 || !is.null(mode_axis_names)) {
    # Plots the chosen column, with its axis name. Also run at the start, in case
    # the browser restored an earlier choice when reloading the page. Showing
    # parts, while the main group dropdown is at "Összes" (or empty), the buttons
    # don't offer the columns relative to the main group: if one of those is chosen,
    # the first column offered is plotted (and checked)
    # instead, until a main group is chosen again. The buttons are hidden while
    # they offer only one column
    chart <- chart |>
      htmlwidgets::onRender("kiadas.columnChoice",
        data = c(list(id = ids$var, axisNames = as.list(setNames(axis_name, var)),
                      parentColumns = as.list(unname(parent_var)), heatmap = heatmap),
                 if (parts) list(mainId = ids$main),
                 if (!is.null(mode_axis_names)) {
                   list(modes = lapply(mode_axis_names, \(names) {
                     list(axisNames = as.list(setNames(names, var)))
                   }))
                 }))
  }
  chart
}

# The series of the line that marks off 1 on a chart of lines over the years that may
# show ratios, comparing the values by their ratios (see add_part_lines() and
# add_country_lines()) or contrasting them so (see country_contrast_chart()): of no
# data, after the lines, which the legend doesn't list (so it can't be switched off),
# with the line, at first none, which kiadas.markOne() (in js/kiadas.js) draws while
# the lines are ratios: as the line of the x axis, in its style, under the lines, and
# neither highlighted nor faded with them
one_line_series <- list(
  id = "one", type = "line", data = list(), silent = TRUE,
  markLine = list(data = list(), symbol = "none", silent = TRUE, animation = FALSE,
                  z = 1, label = list(show = FALSE), emphasis = list(disabled = TRUE),
                  blur = list(lineStyle = list(opacity = 1)))
)

# Showing parts, a category_chart() (see there) colours its lines or stacked areas,
# lists only the parts shown in the legend (see add_part_legend(), which `shown`
# goes to), and shows only the years from their first to their last. With
# `stack = TRUE` and `unit = "%"`, the stacked areas are kept within 0 and 100% (see
# below). In a chart that switches between the values and comparing them, `modes`
# has, by the key of each comparison, the `unit` and the `digits` of the values in
# the tooltip while it shows that, whether the y axis needn't include 0 (`scale`),
# and whether it reaches 1, which a line in the colour of the axes then marks off in
# place of the line of the x axis (`markOne`), as for the ratios (see
# kiadas.modeData() and kiadas.markOne() in js/kiadas.js, and one_line_series)
add_part_lines <- function(chart, stack = FALSE, unit = "", shown = NULL, modes = NULL) {
  if (stack && unit == "%") {
    # The positive parts of a whole stack up to 100%, but rounding errors can put
    # the top a hair above it, and negative parts too small to see push it up as
    # much as they go below 0. ECharts would then run the axis to 120, or down to
    # -20, so an overshoot of less than 0.5% of the axis is cut off, above 100 and
    # below 0. (When the top stays at or below 100, so does ECharts' own maximum.)
    # See kiadas.stackMax() and kiadas.stackMin() in js/kiadas.js
    chart <- e_y_axis(chart, max = htmlwidgets::JS("kiadas.stackMax"),
                      min = htmlwidgets::JS("kiadas.stackMin"))
  }

  # Comparing the values, the line that marks off their ratios at 1
  if (!is.null(modes)) chart$x$opts$series <- c(chart$x$opts$series, list(one_line_series))

  chart |>
    add_part_legend(shown) |>
    htmlwidgets::onRender("kiadas.partLines",
                          data = if (!is.null(modes)) list(modes = modes))
}

# The colours of the parts in a chart of parts (see add_part_legend()) or in a
# country_stack_chart(), and of the lines of a country_lines_chart() and the bars of
# a country_grouped_chart(): ECharts' default palette has 9 colours, so this
# adds 7 for the 16 Hungarian main groups, each picked (among colours of moderate
# lightness and chroma) to differ as much as possible from all the colours before it,
# by CIEDE2000
chart_palette <- c("#5070dd", "#b6d634", "#505372", "#ff994d", "#0ca8df", "#ffd10a",
                   "#fb628b", "#785db0", "#3fbe95", "#666018", "#a04024", "#c3b0e4",
                   "#ab2965", "#167a4e", "#ae9d69", "#027588")

# Colours the series of a chart of parts (a category_chart() showing parts, or a
# plan_actual_chart(), whose parts are its categories), each of the dataset of a part
# (in stack mode, two series), or of a slot that shows one (see add_category_data()
# and add_plan_actual_data()), and named after the part. The legend only lists the
# parts shown, those with rows, coloured as if they were the only ones (from the
# start, and whenever the rows shown change). Series added after this (as the line
# of a plan_actual_chart()) are left out of the legend, and keep their own colours.
# With `shown` (the names of parts), whenever other parts are shown, the legend
# switches on only those of them in `shown`, if any (else all of them); while the
# same parts are shown, what's switched on in the legend stays so
add_part_legend <- function(chart, shown = NULL) {
  datasets <- vapply(chart$x$opts$series, \(s) {
    if (is.null(s$datasetIndex)) NA_integer_ else as.integer(s$datasetIndex)
  }, 0L)
  chart |>
    e_color(chart_palette) |>
    htmlwidgets::onRender("kiadas.partLegend",
      data = c(list(datasets = as.list(datasets)),
               if (!is.null(shown)) list(shown = as.list(shown))))
}

# The title of a category_chart() (see there), if any, from `title` and the choices
# of its filters (see category_ids() for `ids`), and the room for it, for the legend
# and, in a heatmap, for its rows, `row_height` px each on average, with the plot
# at least `min_plot_height` px tall: see below. A heatmap's y axis is named above
# the plot, from its left edge (see add_category_heatmap()), so the lines of the name
# too wide for the room from there to the right edge of the chart (as on phones) are
# broken at their spaces, and the plot moves down by the room for the lines added
# (see fitName() in kiadas.chartLayout(), in js/layout.js). The title ends with the names of
# the main group and of the subgroup chosen (only the main group's for "Összes")
# or, showing `parts`, with the name of the main group and the type of data chosen
# (only the type for "Összes"), as category_names has them. With
# `second = FALSE`, as in a plan_actual_chart(), whose title only follows the main
# group dropdown, the title only names the main group (unless it's "Összes"). The
# chart is also laid out again whenever the controls with the ids `watch_ids`
# change, as they change the legend (as the radio buttons of the colouring of a
# plan_actual_chart()), and whenever its data hook shows other rows (see
# kiadas.showView() in js/kiadas.js). Unless `year_label` is NULL, the title
# ends with the year chosen with the slider `ids$base` (kept in its data-year
# attribute), after `year_label`: in relative mode by default, the base year, after
# "bázisév: ". In a chart that switches between the values and comparing them (see
# category_chart()), `modes` has, by the key of each comparison, the `title` while
# it shows that and, comparing with the base year, the `yearLabel` that the title
# then ends with (see kiadas.modeData() in js/kiadas.js). A chart with several
# legends (as a country_stack_chart(), with one of the parts and one of the
# countries) has them one above the other at the bottom, the first one at the top.
# With `title_forms` (see country_title_forms()), as in a country_waterfall_chart(),
# whose dropdowns choose two countries (or one, the second being fixed by a hidden
# input of its name), the title is `title` with "{from}" replaced by the form in
# title_forms$from of the first one's name (as "Ausztriától", or "az EU27-től"), and
# "{to}" by the form in title_forms$to of the second one's, with its first letter
# capitalized, in case it starts with an article. Where the two are sliders, it's the
# forms of the years chosen with them. With `end_id`, the id of radio buttons, the
# title ends with their choice, after ": "
add_chart_layout <- function(chart, title, ids, parts = FALSE, relative = FALSE,
                             row_height = NULL, min_plot_height = 0, second = TRUE,
                             watch_ids = NULL, year_label = if (relative) "bázisév: ",
                             modes = NULL, title_forms = NULL, end_id = NULL) {
  # The title, if any, with room for it above the plot, and room for the legend
  # below it: ECharts puts the legend at the bottom, and wraps it into more lines
  # when the chart is too narrow for one (as on phones, or showing parts, when it
  # has many items), but only leaves room for one, so the others would cover the
  # horizontal axis. If a name is too long for a line of the legend (as on
  # phones), the names are cut short with an ellipsis, and shown whole on hover.
  # With several legends, each is laid out so, and room is left for all of them
  # (see legendLayout() in js/layout.js)
  chart |>
    htmlwidgets::onRender("kiadas.chartLayout",
      data = c(
        list(
          title = title, mainId = ids$main,
          secondId = if (second) { if (parts) ids$type else ids$sub },
          baseId = if (!is.null(year_label) || !is.null(modes)) ids$base,
          yearLabel = year_label,
          downloadId = ids$download, rowHeight = row_height,
          minPlotHeight = min_plot_height, watchIds = as.list(watch_ids),
          namesId = category_names$id, modes = modes
        ),
        # Only where given, so that the others' data stay as they were
        if (!is.null(title_forms)) list(titleForms = title_forms),
        if (!is.null(end_id)) list(endId = end_id)
      ))
}

# Renders the chart with the id `id` only once it comes within a screen's height of
# the viewport, or before printing, and the data with the ids `needs` (if any) have
# been loaded from their files (see country_values_dependency()), so that loading the
# page only draws the charts in view (see kiadas.defer() in js/kiadas.js). Comes
# after the chart and its download menu, which the chart's code uses
defer_chart <- function(id, needs = NULL) {
  args <- c(jsonlite::toJSON(id, auto_unbox = TRUE), if (length(needs)) jsonlite::toJSON(needs))
  htmltools::tags$script(htmltools::HTML(
    sprintf("kiadas.defer(%s);", paste(args, collapse = ", "))
  ))
}

# The HTML of a chart, as the chart functions return it: first `controls` (its
# filters and other controls, and whatever they need), and the names of the
# categories that the titles end with (see category_names), then the chart in its box
# with its download menu, with the id ids$download (see add_download_menu(), which
# `unit` and `...` go to), and the script that has the chart rendered once it comes
# near the viewport, and the data with the ids `needs` (if any) have been loaded (see
# defer_chart()), all with the page's own JavaScript (see kiadas_dependency)
chart_block <- function(controls, chart, ids, unit, needs = NULL, ...) {
  htmltools::attachDependencies(
    htmltools::tagList(
      controls,
      json_element(category_names$id, category_names$json),
      add_download_menu(chart, unit, id = ids$download, ...),
      defer_chart(ids$chart, needs)
    ),
    kiadas_dependency
  )
}

# The names of the two types of data that a plan_actual_chart() and a
# plan_actual_heatmap() compare, the planned and the actual spending, as elsewhere
# on the page
plan_actual_labels <- as.character(
  HURawData$typeLabel[match(c("original_plan", "actual"), HURawData$type)]
)

# The filters and the scatter plot of the planned (on the x axis) against the
# actual (on the y axis) spending in "Eredmények", in the column `var` of HURawData,
# with a point for each category in each year: for the main groups if the main
# group dropdown is at "Összes", else for the subgroups of the chosen main group
# or, if it has none, for the main group itself, coloured by category. Only the
# Hungarian classification has both types of data (COFOG's data are all actual),
# and only the years with both count. The dashed line marks where the actual
# spending equals the plan. `axis_name` names the x and the y axis, and `unit`
# (unless it's "") follows the values in the tooltip, which also gives the
# deviation from the plan. Radio buttons switch both axes between linear and
# logarithmic (at first logarithmic with `log_scale = TRUE`): on log axes,
# categories of very different sizes all show, and the vertical distance from the
# line shows the relative deviation, but the points whose plan or actual value
# isn't positive are left out. Further radio buttons colour the points by category
# (at first) or by year (see add_plan_actual_colors()). The chart has no title if
# `title` is NULL, else `title` followed by the name of the chosen main group
# (unless it's "Összes").
# As in category_chart(), each call has its own element ids (made from `id`), and
# the chart is only drawn once it comes near the viewport, starting from the
# choices of its controls. The helpers below and those of category_chart() make its
# parts
plan_actual_chart <- function(axis_name, unit, title = NULL, var = "value",
                              log_scale = TRUE, id = paste0(var, "_plan_actual")) {
  ids <- c(category_ids(id), scale = paste0(id, "_scale_filter"),
           color = paste0(id, "_color_choice"))
  # The choices of the radio buttons of the axes
  scales <- c(linear = "Lineáris", log = "Logaritmikus")
  data <- plan_actual_data(var)
  unit_suffix <- unit_suffix_for(unit)

  # A series for each slot (see add_plan_actual_data()), of the dataset of the points
  # of the category in it, in the order of the years, so that the downloaded data and
  # the description list them so. They have ids, by which the data hook names them
  # after their categories (see add_category_lines()). The legend lists the
  # categories shown (see add_part_legend())
  chart <- data_chart(ids$chart)
  chart$x$opts$xAxis <- list(list(type = "value"))
  chart$x$opts$series <- lapply(seq_len(data$slots), \(k) list(
    datasetIndex = k - 1L, encode = list(x = "plan", y = "actual", itemId = "key"),
    id = paste0("slot", k - 1L), type = "scatter", coordinateSystem = "cartesian2d",
    xAxisIndex = 0L, yAxisIndex = 0L, symbolSize = 8, emphasis = list(focus = "series")
  ))
  chart$x$opts$legend <- list(data = list())
  chart <- chart |>
    add_plan_actual_data(ids, data, points = TRUE, log_value = scales[["log"]]) |>
    # Before the line is added (see add_plan_actual_axes()), which isn't a category
    add_part_legend() |>
    add_chart_frame(x_name = axis_name[[1]]) |>
    add_plan_actual_axes(axis_name[[2]], plan_actual_labels, unit_suffix, ids,
                         scales[["log"]], log_scale) |>
    add_plan_actual_colors(ids, data$point_years) |>
    add_chart_description(
      # For each type of the axes
      lapply(c(log = "logaritmikus", value = "lineáris"), \(type) paste0(
        "Pontdiagram ", type, " tengelyekkel, a szaggatott vonalon a tényleges ",
        "érték megegyezik a tervezettel"
      )),
      unit_suffix, 1L,
      points = list(label = "yearchr", x = plan_actual_labels[[1]],
                    y = plan_actual_labels[[2]])
    ) |>
    add_chart_layout(title, ids, second = FALSE, watch_ids = ids$color)

  chart_block(
    htmltools::tagList(
      data$element,
      plan_actual_filters(
        ids, data$choices,
        radio_buttons(id = ids$scale, label = "Tengelyek:", choices = unname(scales),
                      selected = scales[[if (log_scale) "log" else "linear"]],
                      compact = TRUE),
        # It only changes the colours (see add_plan_actual_colors())
        radio_buttons(id = ids$color, label = "Színezés:",
                      choices = c("Kategória" = "category", "Év" = "year"), compact = TRUE)
      )
    ),
    chart, ids, unit, choice_id = ids$scale,
    point_columns = setNames(
      c("yearchr", "plan", "actual"),
      c("Év", paste0(plan_actual_labels, if (unit != "") paste0(" [", unit, "]")))
    )
  )
}

# The data of a plan_actual_chart() or a plan_actual_heatmap() (see there) of the
# column `var` of HURawData, rounded (see round_for_chart()), of the Hungarian
# categories with both a plan and an actual value in some year: the `categories`, in
# the order of their codes, with their main groups (`main`, as in category_data():
# "Összes" for the main groups), their `nameLabel` and `code`; the `years` from
# the first to the last with both for any category, and those with both for some
# category (`point_years`); in an element of JSON (`element`, with the id
# `values_id`), those `years`, the `codes` and the `labels` (their nameLabel) of the
# categories, and for each category, in each of those years (null where it's
# missing), its plan (`plan`), its actual value (`actual`), their ratio (`ratio`,
# missing where the plan isn't positive) and difference (`difference`), rounded as
# in round_for_chart(), and the plan's share of all the planned spending of its year
# (`spending`, in %), which weights the rows of a plan_actual_heatmap(); `choices`, a
# row for each choice of the main group dropdown (`main`) and each category it shows
# (by its position in `categories`, from 0: `k`), and the same as a list of the
# positions by choice (`shown`); and the most categories a choice shows (`slots`),
# as the charts draw each in a slot of its own (see add_plan_actual_data() and
# add_category_heatmap()). "Összes" shows the main groups, and a main group its
# subgroups or, if it has none, itself
plan_actual_data <- function(var) {
  types <- c(original_plan = "plan", actual = "actual")
  long <- CategoryPaths[
    classification == "Magyar" & HURawData$type[key] %chin% names(types), .(
      main = fifelse(sub == "Összes", "Összes", main), nameLabel, code = node,
      yearchr = HURawData$yearchr[key], type = unname(types[HURawData$type[key]]),
      value = HURawData[[var]][key]
    )
  ]
  # Named as the column, which tells how it's rounded
  setnames(long, "value", var)
  round_for_chart(long, var)
  points <- dcast(long, main + nameLabel + code + yearchr ~ type, value.var = var)
  both <- points[!is.na(plan) & !is.na(actual)]
  years <- range(as.integer(both$yearchr))
  years <- as.character(seq(years[1], years[2]))
  points <- points[unique(both[, .(main, nameLabel, code)])[, .(yearchr = years),
                                                            by = .(main, nameLabel, code)],
                   on = .(main, nameLabel, code, yearchr)]
  setorder(points, code, yearchr)
  shares <- CategoryPaths[
    classification == "Magyar" & HURawData$type[key] == "original_plan",
    .(code = node, yearchr = HURawData$yearchr[key], spending = HURawData$prop[key])
  ]
  points <- shares[points, on = .(code, yearchr)]
  points[, `:=`(ratio = signif(fifelse(plan > 0, actual / plan, NA_real_), 6),
                difference = round(actual - plan, 4), spending = signif(spending, 6))]
  categories <- unique(points[, .(main, nameLabel, code)])
  by_category <- \(column) {
    unname(split(points[[column]], factor(points$code, levels = categories$code)))
  }
  values <- shared_json(jsonlite::toJSON(
    list(years = years, codes = categories$code,
         labels = as.character(categories$nameLabel), plan = by_category("plan"),
         actual = by_category("actual"), ratio = by_category("ratio"),
         difference = by_category("difference"), spending = by_category("spending")),
    na = "null", digits = 16, use_signif = TRUE
  ))
  # "Összes" first in the dropdown, then the main groups in the order of their codes
  categories[, k := .I - 1L]
  choices <- rbind(
    categories[, .(main, code, k)],
    categories[main == "Összes" & !as.character(nameLabel) %chin% categories$main,
               .(main = as.character(nameLabel), code, k)]
  )[order(main != "Összes", code)]
  list(categories = categories, years = years,
       point_years = sort(unique(both$yearchr), method = "radix"),
       values_id = values$id, element = values$element, choices = choices,
       shown = lapply(split_sorted(choices$k, choices$main), as.list),
       slots = max(table(choices$main)))
}

# Draws a plan_actual_chart() or a plan_actual_heatmap() (see there), with the ids
# `ids` (see there), with the rows of `data` (see plan_actual_data()) of the
# categories that the main group dropdown shows: at first, and again whenever its
# controls change, in the browser (see kiadas.planActualData() in js/plan-actual.js).
# With `points = TRUE`, as in a plan_actual_chart(), the rows of each category are a
# dataset, in a slot of its own, as the parts of a category_chart() (see
# add_category_data()): the chart has as many slots as the dropdown shows categories
# at most (`slots` of plan_actual_data()), and the categories with rows take up the
# first ones, in their order, with the series of each slot named after its category.
# The rows of a category are those with both a plan (`plan`) and an actual value
# (`actual`) and, while the radio buttons of the axes are at `log_value`, only those
# with positive ones, which log axes can show; each with its year (`yearchr`) and a
# `key`, by which ECharts pairs the points before and after a change as it animates
# it (by default it would pair them by their order, so that when some leave, as when
# a year is switched off in the legend, the others would slide into their places).
# The points of the years switched off in the legend of the years are left out (see
# add_plan_actual_colors()). Otherwise, as in a plan_actual_heatmap(), all the rows
# of the categories shown are a single dataset, in the order of the years (each
# year's rows in the order of the categories), each of a cell, with the category's
# `code`, and the `ratio`, the `difference` and the `spending` of plan_actual_data().
# The other parts of the chart learn which rows are
# shown from kiadas.onFilter(), so this comes before them. (echarts4r doesn't draw
# the chart, so that it's first drawn with its data)
add_plan_actual_data <- function(chart, ids, data, points = FALSE, log_value = NULL) {
  dimensions <- if (points) c("yearchr", "plan", "actual", "key") else
    c("yearchr", "code", "ratio", "difference", "plan", "actual", "spending")
  chart$x$opts$dataset <- rep(list(list(dimensions = as.list(dimensions))),
                              if (points) data$slots else 1L)
  htmlwidgets::onRender(chart, "kiadas.planActualData",
    data = list(valuesId = data$values_id, choices = data$shown, slots = data$slots,
                mainId = ids$main, scaleId = if (points) ids$scale, logValue = log_value,
                points = points))
}

# The filters of a plan_actual_chart() or a plan_actual_heatmap() (see there),
# with the ids `ids` (see there), in a row (see filter_row()): the main group
# dropdown, on the rows of `choices` (see plan_actual_data()), at "Összes" at
# first, followed by the radio buttons in `...` (leaving out NULLs)
plan_actual_filters <- function(ids, choices, ...) {
  filter_row(
    filter_cell(
      wide = TRUE,
      filter_select_dependent(
        id = ids$main,
        label = "Főcsoport:",
        data = choices,
        group = ~main,
        selected = "Összes",
        compact = TRUE
      )
    ),
    lapply(Filter(Negate(is.null), list(...)), filter_cell)
  )
}

# The axes, the tooltip and the dashed line of a plan_actual_chart() (see there),
# with the ids `ids` (see there): the x axis of the plans (named by
# add_chart_frame()), and the y axis, named `y_name`, of the actual values, both
# logarithmic if the radio buttons of the axes are at `log_value`, else linear (at
# first as `log_scale` says, until the buttons are read). Both run over the same
# range, so that the line, where the actual value equals the plan, runs from corner
# to corner: from the smallest to the largest value of the points shown (from the
# start, and whenever they change, as with the type of the axes), with those of the
# years switched off in the legend, on log axes widened to 1, 2 or 5 times a power of
# 10, on linear ones from 0 (unless a value is negative) to the first tick at or
# above the largest value, with the ticks spaced as ECharts would space them. The
# tooltip shows the hovered point's category and year, its plan and actual value
# (named by `type_labels`, followed by `unit_suffix`), and its deviation from the
# plan (see kiadas.planActualTooltip())
add_plan_actual_axes <- function(chart, y_name, type_labels, unit_suffix, ids,
                                 log_value, log_scale = TRUE) {
  axis <- list(
    type = if (log_scale) "log" else "value",
    axisLabel = list(
      showMinLabel = TRUE, showMaxLabel = TRUE, hideOverlap = TRUE,
      formatter = axis_number_label
    )
  )
  chart$x$opts$xAxis[[1]] <- modifyList(chart$x$opts$xAxis[[1]], c(axis, list(
    # Below the labels, as at the end of the axis (where the years' name is) it
    # would stick out of the chart
    nameLocation = "middle", nameGap = 30
  )))
  chart$x$opts$yAxis[[1]] <- modifyList(chart$x$opts$yAxis[[1]],
                                        c(axis, list(name = y_name)))
  # Under the points, left out of the tooltip, and drawn once the range is known
  # (see js/plan-actual.js). Its colour is its own, not ECharts' colour of its place
  # among the series
  chart$x$opts$series <- c(chart$x$opts$series, list(list(
    id = "diagonal", type = "line", data = list(), symbol = "none", silent = TRUE,
    z = 1, color = "#888", lineStyle = list(type = "dashed", width = 1)
  )))

  chart |>
    # Kept within the chart, with its lines wrapped, as the tooltip of the lines
    e_tooltip(trigger = "item", confine = TRUE, extraCssText = "white-space: normal;") |>
    # Room for the name of the x axis, between its labels and the legend
    e_grid(bottom = 100) |>
    htmlwidgets::onRender("kiadas.planActualAxes",
      data = list(scaleId = ids$scale, logValue = log_value,
                  labels = as.list(type_labels), unit = unit_suffix))
}

# The colouring of a plan_actual_chart() (see there), with the ids `ids` (see
# there), chosen with its radio buttons: by category, the series as
# add_part_legend() colours them, or by year, each point in the colour of its year
# among `years` (from dark to light along viridis, without its lightest yellows,
# which would hardly show on white), with the legend then listing the years of the
# points shown. Hovering a year in the legend, or a point, then highlights the
# points of the year and fades the others, as hovering a point highlights its
# category when coloured by category. Clicking a year in the legend switches its
# points off and on, as clicking a category does: they're then left out of the
# description and the data files too (see add_plan_actual_data()), but the axes stay
# as they are. Categories and years switched off stay off while the colouring
# changes, so that, e.g., the points of a few categories can be coloured by year
add_plan_actual_colors <- function(chart, ids, years) {
  colors <- setNames(
    grDevices::colorRampPalette(grDevices::hcl.colors(9, "viridis")[1:8])(length(years)),
    years
  )
  # Series without data, one for each year, which give the legend its years, as
  # in add_category_heatmap(). Highlighting one fades all the points (see
  # js/plan-actual.js)
  chart$x$opts$series <- c(chart$x$opts$series, lapply(years, \(year) {
    list(name = year, type = "scatter", data = list(), color = colors[[year]],
         emphasis = list(focus = "self"))
  }))

  htmlwidgets::onRender(chart, "kiadas.planActualColors",
    data = list(colorId = ids$color, colors = as.list(colors)))
}

# The filters and the heatmap of how much the actual spending in "Eredmények", in
# the column `var` of HURawData, deviated from the plan over the years, as the
# heatmap of category_chart() (see add_category_heatmap()): a row for each
# category, for the main groups if the main group dropdown is at "Összes", else
# for the subgroups of the chosen main group or, if it has none, for the main group
# itself, labelled by its code (and named in full in the legend and the tooltip),
# and a column for each year. The cells are coloured by one of `metrics`, chosen
# with radio buttons labelled `metric_label`, which offer them by their names (the
# first one at first): the ratio of the actual spending to the plan ("ratio",
# missing where the plan isn't positive), on the log scale of ratios, or their
# difference ("difference"), on a linear scale around 0, with `axis_name` on the y
# axis for each, as it tells what the colours show. The tooltip shows the hovered
# cell as that of a plan_actual_chart() shows a point: its category and year, its
# plan and actual value, followed by `unit` (unless it's ""), and its deviation
# from the plan, and then the weight of its row. The heights of the rows follow the
# categories' weights, their shares of the planned spending summed over the years
# shown (proportional to the weights' square roots with `row_scale = "sqrt"`, or
# to the weights themselves with "linear"). As in plan_actual_chart(), only the
# Hungarian classification has both types of data, and a year without both leaves
# the cell empty (as 2002, without a plan). The chart has no title if `title` is
# NULL, else `title` followed by the name of the chosen main group (unless it's
# "Összes"). As in category_chart(), each call has its own element ids (made from
# `id`), and the chart is only drawn once it comes near the viewport
plan_actual_heatmap <- function(axis_name, unit, title = NULL, var = "value",
                                metrics = c("Hányados" = "ratio",
                                            "Különbség" = "difference"),
                                metric_label = "Mérőszám:",
                                row_scale = c("sqrt", "linear"),
                                id = paste0(var, "_plan_actual_heatmap")) {
  row_scale <- match.arg(row_scale)
  ids <- category_ids(id)
  data <- plan_actual_data(var)
  columns <- unname(metrics)
  # By column, in the description for screen readers: a ratio has no unit, and
  # needs two decimals, as in relative mode in category_chart()
  unit_suffix <- list(ratio = "", difference = unit_suffix_for(unit))
  fraction_digits <- list(ratio = 2L, difference = 1L)
  row_names <- heatmap_row_names(data$categories)

  chart <- data_chart(ids$chart, data$years) |>
    add_plan_actual_data(ids, data) |>
    # Its tooltip gives the plan and the actual value, with at most one decimal, as
    # that of plan_actual_chart()
    add_category_heatmap(columns, axis_name, row_names, unit_suffix_for(unit), 1L,
                         heatmap_sizes, row_scale, data$slots,
                         linear = intersect(columns, "difference"), base_weights = FALSE,
                         weight_label = "Átlagos súlya a tervekben",
                         plan_actual = plan_actual_labels) |>
    add_chart_frame() |>
    add_chart_description(
      paste("Hőtérkép, a sorok magassága a kategóriák tervekben mért átlagos",
            if (row_scale == "sqrt") "súlyának négyzetgyökével" else "súlyával",
            "arányos"),
      unit_suffix, fraction_digits, row_names
    ) |>
    add_column_choice(ids, columns, axis_name, character(), heatmap = TRUE) |>
    add_chart_layout(title, ids, second = FALSE,
                     row_height = heatmap_sizes$row,
                     min_plot_height = heatmap_sizes$plot)

  chart_block(
    htmltools::tagList(
      data$element,
      plan_actual_filters(
        ids, data$choices,
        if (length(metrics) > 1) {
          radio_buttons(id = ids$var, label = metric_label, choices = metrics,
                        compact = TRUE)
        }
      )
    ),
    # Without a unit in the headers of the data files, as they start with the name of
    # the y axis, which gives the unit of the metric chosen
    chart, ids, "", choice_id = if (length(metrics) > 1) ids$var,
    download_axis_name = TRUE, row_names = row_names
  )
}

# The Hungarian names of the countries in RawData, by their codes (geo): the member
# states of the EU (see countries.R)
country_names <- setNames(CountryTable$name, CountryTable$geo)
# And those of the groups of countries, their codes (see countries.R), whose prop,
# propgdp and propParent are the averages of their members', weighted by their GDP. A
# country_chart() shows them among the countries, in grey
group_names <- setNames(names(country_groups), names(country_groups))

# The ids of the elements of a chart of the countries with the id `id`, named as
# category_ids() names them, as add_chart_layout() reads them: of its main group
# dropdown, of its subgroup dropdown (unless `sub` is FALSE), of the radio buttons of
# its columns, with `contrast = TRUE` of the radio buttons of the measure of the
# contrast (in a country_contrast_chart() or a country_contrast_heatmap(), or in a
# country_waterfall_chart() that shows the ratios too), with
# `compare = TRUE` of the radio buttons that switch between the values and comparing
# them, and of those of the method of the comparison (see comparison_filters()), of the slider of its year
# (`base`, unless `year` is FALSE; comparing the values, of the base year), of its
# download menu, and of the chart itself
country_ids <- function(id, sub = TRUE, year = TRUE, compare = FALSE, contrast = FALSE) {
  c(list(main = paste0(id, "_main_group")),
    if (sub) list(sub = paste0(id, "_subgroup")),
    list(var = paste0(id, "_var_choice")),
    if (contrast) list(contrast = paste0(id, "_contrast_choice")),
    if (compare) {
      list(mode = paste0(id, "_mode_choice"), method = paste0(id, "_method_choice"))
    },
    if (year) list(base = paste0(id, "_year")),
    list(download = paste0(id, "_download"), chart = paste0(id, "_chart")))
}

# The names of the countries `countries` (those with data: see country_data()) in
# the order the charts of the countries list them: first those of `first` (by their
# codes, which must have names: see country_names and group_names), in their order,
# then the others, in alphabetical order by the Hungarian rules (in which É goes with
# E). A list of the names of `first` with data (`first`), and of all the countries,
# in that order (`all`)
country_order <- function(first, countries) {
  geo_names <- c(country_names, group_names)
  absent <- setdiff(first, names(geo_names))
  if (length(absent) > 0) stop("No name for the countries ", toString(absent))
  first <- intersect(geo_names[first], countries)
  list(first = first,
       all = c(first, stringi::stri_sort(setdiff(countries, first), locale = "hu")))
}

# The HTML of a chart of the countries (see chart_block()) with the ids `ids` (see
# country_ids()), of the `data` of country_data(): the `controls` (see
# country_filters()), which choose the plotted column with radio buttons if `var` has
# several, then the chart, which is only drawn once the values of the countries have
# been loaded from their file (see country_values_dependency()), and whose data files
# start with the name of the y axis, which tells what the values are relative to (as
# the headers of their columns only name the countries, or the category and the
# year). The files are named after the choices of the radio buttons `choice_id` (see
# add_download_menu()), by default those of the columns, if there are several. `...`
# go to add_download_menu()
country_block <- function(controls, chart, ids, data, unit, var,
                          choice_id = if (length(var) > 1) ids$var, ...) {
  htmltools::attachDependencies(
    chart_block(controls, chart, ids, unit, needs = data$values_id,
                choice_id = choice_id, download_axis_name = TRUE, ...),
    country_values_dependency(data$values_id, data$values),
    append = TRUE
  )
}

# The filters and the bar chart of how much each country spent on a category of
# COFOG in a year, by Eurostat's accrual-based data (type "actual_cofog") in
# RawData, in the column `var`: a bar for each country (or group of countries: see
# group_names) with data, from the largest value on the left to the smallest on the
# right, with `axis_name` on the y axis and `unit` (unless it's "") after the values
# in the tooltip. The category is chosen with two dropdowns, as in category_chart():
# one of the main groups (at first Egészségügy) and one of its subgroups, after
# "Összes" for the main group as a whole (at first), and the year with a slider,
# among the years with data for the category (at first the last one with data for
# the most countries, as the latest years may only have data for a few). If `var`
# has several columns, the chart plots the one chosen with radio buttons labelled
# `var_label`, which offer them by their names (the first one at first), and
# `axis_name` may give a different name for each. The columns relative to the main
# group (named ...Parent, like propParent) are only offered while a subgroup is
# chosen, not for "Összes" (see country_filters()). With `total = TRUE`, the main
# group dropdown also offers the total spending (see total_label), first, for which
# the columns relative to the total spending aren't offered either (see total_var()),
# nor those relative to the main group, as it has none; but the radio buttons are
# shown even if that leaves them a single column. With `unit = "%"`, the y axis
# ends at 100 at most, unless a value shown is above it (see percent_axis_max()).
# The bar of the country `highlight` (by its code; none if NULL) stands out in
# another colour, with its name in bold, and those of the groups of countries are
# grey. The chart has no title if `title` is NULL, else `title` followed by the
# names of the main group and of the subgroup (unless it's "Összes"), as in
# category_chart(), and the year. As in category_chart(), each call has its own
# element ids (made from `id`), and the chart is only drawn once it comes near the
# viewport, then starting from the current choices of its controls. The helpers
# below and those of category_chart() make its parts
country_chart <- function(var, axis_name, unit, title = NULL, var_label = NULL,
                          highlight = "HU", total = FALSE,
                          id = paste0(var[[1]], "_country")) {
  ids <- country_ids(id)
  columns <- unname(var)
  axis_name <- rep_len(axis_name, length(var))
  data <- country_data(columns)
  # After the values, in the tooltip and in the description for screen readers,
  # with at most this many decimals, as in category_chart()
  unit_suffix <- unit_suffix_for(unit)
  fraction_digits <- 1L
  highlight <- if (!is.null(highlight)) country_names[[highlight]]
  
  # At first Egészségügy as a whole, in the first column, in the last year with
  # data for the most countries
  category <- data$categories[code == "GF07", label]
  by_year <- data$values[[category]][[columns[[1]]]]
  counts <- vapply(by_year, \(values) sum(!is.na(values)), 0L)
  years <- names(by_year)[counts > 0]
  year <- max(names(by_year)[counts == max(counts)])
  
  # Drawn as it is at first, though add_country_bars() draws it again at once,
  # in case the browser restored other choices of the controls
  chart <- data.table(country = data$countries, value = by_year[[year]])[
    !is.na(value)][order(-value)] |>
    e_chart(country, elementId = ids$chart) |>
    e_bar(value) |>
    # A single series, which the title names
    e_legend(show = FALSE) |>
    # The country and its value, as in the tooltip of the lines in
    # add_category_lines(): kept within the chart, with its lines wrapped. The value
    # of a bar is the second element of its data (the first is its country)
    e_tooltip(trigger = "axis", axisPointer = list(type = "shadow"), confine = TRUE,
              extraCssText = "white-space: normal;",
              formatter = line_tooltip(fraction_digits, unit_suffix,
                                       value = "value.1")) |>
    e_y_axis(name = axis_name[[1]], max = percent_axis_max(unit),
             axisLabel = list(formatter = axis_number_label)) |>
    add_chart_frame(x_name = "Ország") |>
    # ECharts shrinks the plot so that the labels of the x axis (see below) end
    # within these bounds, which leave room for the credit below them
    e_grid(outerBounds = list(left = 0, right = 0, top = 0, bottom = 25))
  # Every country is labelled, vertically (unless the labels would overlap, as on
  # phones: see add_chart_frame()), the highlighted one in bold
  chart$x$opts$xAxis[[1]]$axisLabel <- modifyList(
    chart$x$opts$xAxis[[1]]$axisLabel,
    c(list(interval = 0, rotate = 90), highlight_axis_labels(highlight))
  )
  chart <- chart |>
    add_country_bars(ids, data, columns, axis_name, year, highlight, total) |>
    add_chart_description("Oszlopdiagram, az országok csökkenő sorrendben",
                          unit_suffix, fraction_digits) |>
    # The title names the chosen main group, subgroup and year. (category_names, which
    # the title is made from as in a category_chart(), has the same COFOG categories,
    # and the total)
    add_chart_layout(title, ids, year_label = "")
  
  country_block(
    country_filters(ids, data$categories, category, var, var_label, years, year,
                    total = total),
    chart, ids, data, unit, var
  )
}

# The data of a country_chart(), a country_lines_chart() or a country_heatmap() (see
# there) of the columns `columns` of RawData: the `categories` of COFOG, each main
# group followed by its subgroups, with their codes (`code`), the codes of their main
# groups (`main`), their labels (`label`, their nameLabel, as the dropdowns show
# them) and their names (`name`); the `total` spending (see total_label), which has no
# code, so it isn't among them, with its `label` and `name`; the Hungarian names of
# the `countries` with data, including the groups of countries (see country_names and
# group_names), whose names are also in `groups`, with the `members` of each group (by
# its name: their `positions` among `countries`, and how many it has, its `size`), of
# which the tooltips tell how many a value is the average of (see kiadas.groupName() in
# js/kiadas.js); and their `values`, for each
# category and for the total (by label) and column
# (the columns sorted, so that the charts of the same columns make the same file,
# whatever their order), in each year with data for any country (by year), in the
# order of `countries`, NA where a country has none, which the page loads from a file
# of their own, under the id `values_id` (see country_values_dependency()). The
# countries and the columns are sorted by their bytes (as sort(method = "radix")
# sorts), not in the collation of the R session, so that the page is the same
# whatever locale renders it. The charts draw from these in the
# browser, as echarts4r would embed every row of the data in the page, with the
# names of the columns, which would make it several megabytes larger. For the same
# reason, the values are rounded to 6 significant digits, as the percentages in
# round_for_chart(): more than the bars, the lines, the cells, the tooltips and the
# data files need, but a country_lines_chart() may compare them, and fewer digits
# would leave the ratios and the differences of close values (as of consecutive
# years) inexact
country_data <- function(columns) {
  columns <- sort(unique(columns), method = "radix")
  rows <- RawData[type == "actual_cofog" & (!is.na(cofog) | level == "total")]
  geo_names <- c(country_names, group_names)
  # A country without a name would be shown as "NA"
  absent <- setdiff(rows$geo, names(geo_names))
  if (length(absent) > 0) stop("No name for the countries ", toString(absent))
  geo_codes <- sort(unique(rows$geo), method = "radix")
  rows[, `:=`(country = match(geo, geo_codes), label = as.character(nameLabel))]
  categories <- unique(rows[!is.na(cofog), .(code = cofog, main = cofogParent, label, name)])
  # A main group's code comes right before those of its subgroups
  setorder(categories, code)
  total <- unique(rows[level == "total", .(label, name)])
  values <- lapply(split(rows, by = "label"), \(category) {
    by_year <- split(category, by = "yearchr", sorted = TRUE)
    setNames(lapply(columns, \(column) lapply(by_year, \(year) {
      values <- rep(NA_real_, length(geo_codes))
      values[year$country] <- signif(year[[column]], 6)
      values
    })), columns)
  })
  countries <- unname(geo_names[geo_codes])
  # The members of each group of countries, by its name: their positions among the
  # countries (of those with data), and how many members it has
  members <- lapply(country_groups, \(geo) {
    positions <- match(country_names[geo], countries) - 1L
    list(positions = as.list(positions[!is.na(positions)]), size = length(geo))
  })
  list(categories = categories, total = total, countries = countries,
       groups = unname(group_names), members = members, values = values,
       # The same for the same columns, in whatever order
       values_id = paste0("country_values_", paste(columns, collapse = "_")))
}

# The `values` of country_data(), as a file of their own, as they would make the page
# about 1.5 MB larger, while only the charts at its end need them: the page loads them
# once it has loaded, as soon as the browser is idle, or as soon as a chart needs them,
# if that's earlier (see kiadas.defer() in js/kiadas.js). A dependency (see
# htmltools::htmlDependency()) whose attachment is the file: Quarto copies it beside
# the page's other libraries, and the page links to it in its head, without loading
# it. The file is a script, which registers the values under the id `id` (see
# kiadas.provide()), as browsers refuse to fetch a file for a page opened from the
# disk, but load scripts, in ASCII, so that it's read the same whatever encoding the
# browser takes it to be in. The charts of the same columns share it, as a page has a
# single dependency of each name (and make the same file for it, as country_data()
# sorts the columns, so the page has the file of its version). Its version, and so its
# folder, comes from the
# values, so that a browser never takes the values of a new page from its cache of
# earlier ones (Quarto removes the folders of the earlier versions)
country_values_dependency <- function(id, values) {
  json <- as.character(jsonlite::toJSON(values, na = "null", digits = 16, use_signif = TRUE))
  dir <- file.path(tempdir(), id)
  dir.create(dir, showWarnings = FALSE)
  # As a string, which JSON.parse() reads faster than a script reads the same as a
  # literal
  writeLines(sprintf('kiadas.provide("%s", JSON.parse("%s"));', id,
                     stringi::stri_escape_unicode(json)),
             file.path(dir, "values.js"))
  hash <- digest::digest(json, algo = "xxhash64", serialize = FALSE)
  htmltools::htmlDependency(id, paste0("1.0.", strtoi(substr(hash, 1, 7), 16L)),
                            src = dir, attachment = c(data = "values.js"), all_files = TRUE)
}

# The controls of a country_chart() (see there), with the ids `ids` (see there), in
# a row (see filter_row()): the dropdown of the main groups of the
# `categories` (see country_data()), at first at the one labelled `category`, and
# that of the subgroups of the chosen one, after "Összes" for the main group as a
# whole, which is chosen whenever the main group changes; the radio buttons of the
# columns `var`, if there are several, labelled `var_label`, which only offer the
# columns relative to the main group (named ...Parent, like propParent) while a
# subgroup is chosen (see below); and unless `years` is NULL (as in a
# country_lines_chart() or a country_heatmap()), the slider of the year, at first at
# `year` among `years`, which the chart takes over once it's drawn (see
# add_country_bars()). With `parts = TRUE`, as in a country_stack_chart() or a
# country_grouped_chart(), there's no subgroup dropdown: the main group dropdown
# offers "Összes" first, for the whole made up of the main groups, and the radio
# buttons only offer the columns relative to the main group while a main group is
# chosen. With `total = TRUE` (but not with `parts`), the main group dropdown offers
# the total spending first (see total_label), whose only subgroup is "Összes", and
# while it's chosen, the radio buttons don't offer the columns relative to the total
# spending either (see total_var()), but they're shown even if they then offer only
# one, so that they still tell which one the chart shows. With a `contrast`, as in a
# country_contrast_chart() or a country_contrast_heatmap(), the radio buttons of the
# columns are followed by those of the measure of the contrast, labelled
# `contrast_label`: the ratios ("ratio",
# "Hányados") or the differences ("difference", "Különbség"), at first at
# `contrast`. With `switchable = TRUE`,
# as in a country_lines_chart() that compares the values, the controls of the
# comparison follow these (see comparison_filters(), which
# `differences`, `previous` and `display` go to): the radio buttons that switch
# between the values and comparing them, those of the method of the comparison (with
# `differences`; a contrast chart has none, as it compares each measure by its own
# method), and the slider of the base year (in place of that of the year, as `years`
# is NULL)
country_filters <- function(ids, categories, category, var, var_label, years = NULL,
                            year = NULL, parts = FALSE, switchable = FALSE,
                            differences = FALSE, previous = FALSE, display = "value",
                            contrast = NULL, contrast_label = NULL, total = FALSE) {
  if (total && parts) stop("A chart of the parts of a whole can't offer the total spending")
  # The choices of the subgroup dropdown, for each main group (by label), after those
  # of the total, if it's offered
  groups <- split(categories, by = "main")
  subgroups <- c(
    if (total) setNames(list("Összes"), total_label),
    setNames(lapply(groups, \(group) c("Összes", group[code != main, label])),
             vapply(groups, \(group) group[code == main, label], ""))
  )
  # The columns relative to the main group, which are 100% for every country for
  # the main group as a whole
  parent_var <- unname(var[endsWith(var, "Parent")])
  # In an element of its own, which the other charts of the countries share (see
  # shared_json())
  shared_subgroups <- shared_json(jsonlite::toJSON(subgroups))
  
  filter_row(
    filter_cell(
      wide = TRUE,
      htmltools::tags$label(class = "form-label small mb-1", `for` = ids$main,
                            "Főcsoport:"),
      htmltools::tags$select(
        id = ids$main, class = "form-select form-select-sm",
        # With `parts`, only the main groups made up of subgroups
        lapply(if (parts) c("Összes", names(subgroups)[lengths(subgroups) > 1]) else
          names(subgroups), \(label) {
            htmltools::tags$option(value = label, selected = if (label == category) NA,
                                   label)
          })
      )
    ),
    if (!parts) filter_cell(
      wide = TRUE,
      htmltools::tags$label(class = "form-label small mb-1", `for` = ids$sub,
                            "Csoport:"),
      htmltools::tags$select(id = ids$sub, class = "form-select form-select-sm")
    ),
    if (length(var) > 1) filter_cell(
      # While the buttons offer only one column, as they may at first, for
      # "Összes" (see kiadas.countryFilters() in js/filters.js)
      hidden = if (length(setdiff(var, parent_var)) < 2) NA,
      radio_buttons(id = ids$var, label = var_label, choices = var, compact = TRUE)
    ),
    # In the order of the radio buttons of the method of the comparison of the other
    # charts, which offer the same choices
    if (!is.null(contrast)) filter_cell(
      radio_buttons(id = ids$contrast, label = contrast_label,
                    choices = c("Hányados" = "ratio", "Különbség" = "difference"),
                    selected = contrast, compact = TRUE)
    ),
    if (switchable) {
      comparison_filters(ids, relative = TRUE, switchable = TRUE,
                         differences = differences, previous = previous,
                         display = display)
    },
    if (!is.null(years)) year_slider(ids$base, years, year),
    # Fills in the subgroup dropdown, whenever the main group changes, and at once,
    # as the page is read (as in filter_select_dependent()), for the main group
    # chosen then, which the browser may have restored when reloading the page. The
    # change of the subgroup is what the chart follows (see add_country_bars()).
    # Whenever the subgroup changes, the radio buttons (if any) are updated first, as
    # the chart only starts listening once it's drawn: as in add_column_choice(),
    # while the subgroup dropdown is at "Összes", they don't offer the columns
    # relative to the main group, and if one of those is chosen, the first column
    # offered is checked (and plotted) instead, until a subgroup is chosen again.
    # The buttons are hidden while they offer only one column. With `parts`, the
    # buttons follow the main group dropdown in the same way, at once, as the page
    # is read. With `total`, while the total is chosen, they don't offer the columns
    # relative to the total spending either, but they're shown even if they then offer
    # only one. After the controls, which it uses
    shared_subgroups$element,
    htmltools::tags$script(htmltools::HTML(sprintf(
      "kiadas.countryFilters({
        subgroups: %s, parentColumns: %s, mainId: %s, hasSub: %s, subId: %s,
        choiceId: %s%s
      });",
      jsonlite::toJSON(shared_subgroups$id, auto_unbox = TRUE),
      jsonlite::toJSON(parent_var),
      jsonlite::toJSON(ids$main, auto_unbox = TRUE),
      # No subgroup dropdown with `parts`
      jsonlite::toJSON(!parts, auto_unbox = TRUE),
      jsonlite::toJSON(ids$sub, auto_unbox = TRUE),
      # No element has this id if there's only one column
      jsonlite::toJSON(ids$var, auto_unbox = TRUE),
      # Only where the total is offered, so that the others' scripts stay as they were
      if (total) {
        sprintf(", total: %s, totalColumns: %s",
                jsonlite::toJSON(total_label, auto_unbox = TRUE),
                jsonlite::toJSON(total_var(var)))
      } else ""
    )))
  )
}

# The slider of the year of a chart of the countries (see country_filters() and
# country_waterfall_filters()), or of either year of a year_waterfall_chart(), with
# the id `id`, for the row of its filters: at first at `year` among `years`, with the
# chosen year beside it, after `label`. The chart takes it over once it's drawn,
# offering the years it has data for (see add_country_bars())
year_slider <- function(id, years, year, label = "Év: ") {
  filter_cell(
    wide = TRUE,
    htmltools::tags$label(
      class = "form-label small mb-1", `for` = id, label,
      # The chosen year, which the chart updates, and also gives to screen readers
      # as the value of the slider
      htmltools::tags$span(id = paste0(id, "_value"), `aria-hidden` = "true", year)
    ),
    # Its value is the position of the year among those offered
    htmltools::tags$input(type = "range", class = "form-range", id = id,
                          min = 0, max = length(years) - 1, step = 1,
                          value = match(year, years) - 1, `aria-valuetext` = year)
  )
}

# The bars of a country_chart() (see there), with the ids `ids` (see there), from
# `data` (see country_data()): a bar for each country with a value for the category
# chosen with the dropdowns (the main group itself if the subgroup dropdown is at
# "Összes"), in the column chosen with the radio buttons (or in the only one of
# `columns`), in the year chosen with the slider, sorted from the largest value to
# the smallest (the ties by name). The y axis is named after the column, in
# `axis_name`, and the series after the category and the year, which thus name the
# values in the tooltip, in the description for screen readers and in the data
# files. The slider offers the years with a value for the category in the column,
# and when the choices change, it keeps its year if that's still offered, else it
# moves to the nearest one that is. It starts from `year` (not from where the
# browser may have restored it when reloading the page, as the years offered may
# differ). The chosen year is also shown beside the slider, and kept in its
# data-year attribute for the title, which is set after this so that it reads the
# year already updated (see add_chart_layout()). The bar of the country named
# `highlight` (if any) is orange, the fourth colour of ECharts' palette, whose first
# colours the bars of the other countries, and those of the groups of countries
# (`groups` in `data`) are grey. With `total = TRUE`, the dropdowns may also choose the
# total spending (see country_filters())
add_country_bars <- function(chart, ids, data, columns, axis_name, year, highlight,
                             total = FALSE) {
  # The names of the categories that the dropdowns choose from, by their labels
  named <- rbind(if (total) data$total, data$categories[, .(label, name)])
  htmlwidgets::onRender(chart, "kiadas.countryBars",
    data = list(
      mainId = ids$main, subId = ids$sub, columnId = if (length(columns) > 1) ids$var,
      yearId = ids$base, year = year, columns = as.list(columns),
      axisNames = as.list(setNames(axis_name, columns)),
      names = as.list(setNames(named$name, named$label)),
      countries = as.list(data$countries), groups = as.list(data$groups),
      groupMembers = data$members, valuesId = data$values_id, highlight = highlight
    ))
}

# The end of the y axis of a country_chart(), a country_lines_chart() or a
# country_grouped_chart() of values in `unit`: unless it's "%", NULL, for ECharts'
# own end. Their percentages are shares of a whole (see add_country_heatmap()), so
# with "%", the axis ends at 100 at most while no value shown (no bar, or no value of
# the lines switched on in the legend) is above it. ECharts rounds the end of the
# axis up to a multiple of its step,
# which takes it beyond 100 when large negative values widen its range (as to 120,
# with a step of 30), and then it ends at 100 instead. A value above 100 (a part
# larger than its whole, as when the other parts are negative) is left to ECharts,
# so that it's shown in full. With `stacked = TRUE`, as in a country_stack_chart(),
# the values are the tops of stacked parts, which add up to a whole of 100% a hair
# above 100 from rounding errors, or as much above it as negative parts too small to
# see go below 0, so an overshoot of less than 0.5% of the axis is cut off, as in
# add_part_lines() (see kiadas.percentAxisMax() in js/kiadas.js)
percent_axis_max <- function(unit, stacked = FALSE) {
  if (unit != "%") return(NULL)
  htmlwidgets::JS(sprintf("kiadas.percentAxisMax(%s)",
                          jsonlite::toJSON(stacked, auto_unbox = TRUE)))
}

# The filters and the line chart of how much each country spent on a category of
# COFOG over the years, by Eurostat's accrual-based data (type "actual_cofog") in
# RawData, in the column `var`: a line for each country (or group of countries: see
# group_names), over the years with data for the category, with `axis_name` on the y
# axis and `unit` (unless it's "") after the values in the tooltip. The category is
# chosen with two dropdowns, as in country_chart() (at first Egészségügy as a
# whole). If `var` has several columns, the chart plots the one chosen with radio
# buttons labelled `var_label`, which offer them by their names (the first one at
# first), and `axis_name` may give a different name for each; the columns relative
# to the main group only while a subgroup is chosen, as in country_chart(). The
# legend lists all the countries, but at first only the lines of `shown` (by their
# codes) are on, and the others can be switched on there: `shown` come first in the
# legend, in their order, and the others after them, in alphabetical order. The line
# of the country `highlight` (by its code; none if NULL) stands out in orange, as its
# bar in a country_chart(), and is thicker than the others. With `unit = "%"`, the
# y axis ends at 100 at most, unless a line switched on in the legend has a value
# above it, as in country_chart(). The chart has no title if `title` is NULL, else
# `title` followed by the names of the main group and of the subgroup (unless it's
# "Összes"), as in category_chart(). With `total = TRUE`, the main group dropdown
# also offers the total spending, as in a country_chart() (see there).
# With a `base_year` and `relative_axis_name`, the chart switches between the values
# and comparing them, as a category_chart() does (see there), with radio buttons
# ("Megjelenített érték"): at first it shows what `display` says, the values
# ("value"), as without those, or each line divided by its own value in the base year
# ("relative"; missing if that isn't positive), chosen with a slider among the years
# of the x axis, at first `base_year` or else the nearest one (and kept, or moved to
# the nearest one, when the category or the column changes, as in a
# category_chart()), with `relative_axis_name` on the y axis (which may give a
# different name for each column, as `axis_name`) and `relative_title` as the title
# (by default `title`), which then ends with the base year; the slider is only shown
# then. With `previous_axis_name` as well, the radio buttons also offer each line
# divided by its value in the previous year (missing where that has none), with
# `previous_axis_name` on the y axis and `previous_title` as the title (by default
# `title`). With `difference_axis_name` as well, further radio buttons ("Viszonyítás
# módszere"), shown with either comparison, switch between the ratios (at first) and
# the differences (from the base year, or from the previous year), in the unit of the
# values (in percentage points between percentages), with `difference_axis_name` on
# the y axis (by column, as `axis_name`), or `previous_difference_axis_name` for the
# previous year. The ratios have no unit, and two decimals in the tooltip. While
# comparing, the y axis is left to ECharts with `unit = "%"` too (see
# percent_axis_max()), as the values compared aren't percentages of a whole, and that
# of the ratios needn't include 0, as they're compared with 1, but reaches 1, which a
# line in the colour of the axes marks off in place of the line of the x axis (see
# add_country_lines()). As in
# category_chart(), each call has its own element ids (made from `id`, which by
# default tells what it compares, so that the charts of the same column don't share
# them), and the chart is only drawn once it comes near the viewport, then starting
# from the current choices of its controls. The helpers below (country_lines_block(),
# which it shares with a country_contrast_chart()), what it shares with a
# country_heatmap() (country_years_setup(), add_country_years() and
# country_years_block()), and those of country_chart() and of category_chart() make
# its parts
country_lines_chart <- function(var, axis_name, unit, title = NULL, var_label = NULL,
                                highlight = "HU",
                                shown = c(highlight, "EU27", "EU15", "EU11", "V4"),
                                base_year = NULL, relative_axis_name = NULL,
                                relative_title = title, difference_axis_name = NULL,
                                previous_axis_name = NULL,
                                previous_difference_axis_name = NULL,
                                previous_title = title,
                                display = c("value", "relative", "previous"),
                                total = FALSE,
                                id = paste0(var[[1]], "_country_lines",
                                            if (!is.null(relative_axis_name)) "_switch",
                                            if (!is.null(difference_axis_name)) {
                                              "_difference"
                                            },
                                            if (!is.null(previous_axis_name)) "_previous")) {
  display <- match.arg(display)
  s <- country_years_setup(var, axis_name, unit, highlight, shown, base_year,
                           relative_axis_name, relative_title, difference_axis_name,
                           previous_axis_name, previous_difference_axis_name,
                           previous_title, display, id, total = total)
  country_lines_block(s, title, var, var_label)
}

# The filters and the line chart of how Hungary's spending on a category of COFOG
# compared with that of each other country (or group of countries: see group_names)
# over the years, by Eurostat's accrual-based data (type "actual_cofog") in RawData,
# in the column `var`: a line for each country but `reference` (by its code), of the
# reference's value contrasted with the country's, by their ratio (the reference's
# value divided by the country's, missing unless that's positive) or by their
# difference (the reference's value less the country's, in difference_unit() of
# `unit`), as radio buttons labelled `contrast_label` (which names the reference)
# choose, at first `contrast`. Each line is drawn over the years with a value of the
# reference and of a country, with a gap where either has none. The ratios have no
# unit, and two decimals in the tooltip, and the differences one, as the values in a
# country_lines_chart(); the y axis of the ratios needn't include 0, but always
# includes 1, where the two are on a par, which a line in the colour of the axes
# marks off (see add_country_lines()), as the x axis marks off 0 on that of the
# differences, which always includes it. The legend lists the other countries
# alone, `shown` (by their codes)
# switched on at first, as in a country_lines_chart(), whose colours their lines take,
# and no line is highlighted. Its other controls, and what they do, are those of a
# country_lines_chart() (see there, which describes the other arguments), with
# radio buttons ("Megjelenített érték") that switch between the contrasts and
# comparing them with a base year or with the previous year (see kiadas.comparison()
# in js/kiadas.js), given a `base_year` and `relative_axis_name`: so these compare the
# contrasts of the measure chosen, each measure by its own method, without radio
# buttons of the method. The differences are compared by their differences (in
# difference_unit() of `unit`), and the ratios by their ratios: so a comparison is the
# reference's own change since the year it's compared with, less the country's (for
# the ratios, its relative change divided by the country's), the difference (or the
# ratio) of their lines in a country_lines_chart() that compares them so. (The other
# two methods would mix the two: the ratios of the differences divide by a gap of
# either sign, often near 0, and the differences of the ratios depend on how large the
# ratios are.) As its axes name what the chart shows, for the contrasts and for their
# comparisons (and maybe for each column), `axis_name`, `relative_axis_name` and
# `previous_axis_name` are each a list of the names for the ratios (`ratio`) and for
# the differences (`difference`), each of them as for a country_lines_chart(). The
# titles are the same for both. The data files are also named after the measure (see
# add_download_menu()). The helpers of a country_lines_chart() make its parts
country_contrast_chart <- function(var, axis_name, unit, title = NULL, var_label = NULL,
                                   reference = "HU",
                                   shown = c("EU27", "EU15", "EU11", "V4"),
                                   contrast = c("ratio", "difference"),
                                   contrast_label = "Magyarország összevetése:",
                                   base_year = NULL, relative_axis_name = NULL,
                                   relative_title = title, previous_axis_name = NULL,
                                   previous_title = title,
                                   display = c("value", "relative", "previous"),
                                   total = FALSE,
                                   id = paste0(var[[1]], "_country_contrast",
                                               if (!is.null(relative_axis_name)) {
                                                 "_switch"
                                               },
                                               if (!is.null(previous_axis_name)) {
                                                 "_previous"
                                               })) {
  contrast <- match.arg(contrast)
  display <- match.arg(display)
  # Without the names of the axes of the comparisons by the differences, as each
  # measure is compared by its own method (see country_years_setup())
  s <- country_years_setup(var, axis_name, unit, NULL, shown, base_year,
                           relative_axis_name, relative_title, NULL,
                           previous_axis_name, NULL, previous_title, display, id,
                           reference = reference, contrast = contrast, total = total)
  country_lines_block(s, title, var, var_label, contrast_label = contrast_label)
}

# The HTML of a country_lines_chart() or a country_contrast_chart() (see there, and
# country_years_setup() for `s`), titled `title`, of the columns `var` (chosen with
# radio buttons labelled `var_label`, if there are several), as country_years_block()
# makes it (which `...` go to)
country_lines_block <- function(s, title, var, var_label, ...) {
  # The names of the lines, in the order of the legend (and of the tooltip and the
  # data files), and those switched off in the legend at first (in a contrast chart,
  # without the reference, which has no line)
  lines <- s$order$all
  others <- setdiff(s$data$countries, c(s$order$first, s$reference))
  
  # The lines, without their points, which add_country_lines() adds at once, as it
  # does the years of the x axis (an empty list of them here would make echarts4r's
  # e_x_axis() warn): that of `highlight` thicker than the others, and drawn over them
  # (whose z is ECharts' default for lines, 3). Hovering a line, or its name in the
  # legend, highlights it, as in category_chart()
  chart <- e_chart(elementId = s$ids$chart)
  chart$x$opts$xAxis <- list(list(type = "category", boundaryGap = TRUE))
  chart$x$opts$series <- c(
    lapply(lines, \(name) c(
      list(name = name, type = "line", data = list(), emphasis = list(focus = "series")),
      if (identical(name, s$highlight)) list(lineStyle = list(width = 3), z = 4)
    )),
    # After the lines, in a chart that may show ratios, the series of the line that
    # marks them off at 1 (see add_country_lines())
    if (s$switchable || !is.null(s$contrasts)) list(one_line_series)
  )
  chart$x$opts$legend <- list(
    data = as.list(lines),
    selected = as.list(setNames(rep(FALSE, length(others)), others))
  )
  chart <- chart |>
    # As the tooltip of the lines in add_category_lines(), but the value of a point
    # is the second element of its data (the first is its year), as the data aren't
    # rows of a dataset here, and the title is the year on the axis
    e_tooltip(trigger = "axis", confine = TRUE, extraCssText = "white-space: normal;",
              formatter = line_tooltip(s$fraction_digits, s$unit_suffix,
                                       value = "value.1", title = "axisValue")) |>
    # The contrasts aren't percentages of a whole (see percent_axis_max())
    e_y_axis(name = s$axis_name[[1]],
             max = if (is.null(s$contrasts)) percent_axis_max(s$unit),
             axisLabel = list(formatter = axis_number_label)) |>
    add_chart_frame() |>
    add_country_lines(s) |>
    add_chart_description(
      "Vonaldiagram", s$unit_suffix, s$fraction_digits,
      modes = if (is.null(s$contrasts)) comparison_descriptions(s$comparisons, s$unit),
      contrasts = per_contrast(s$contrasts, \(k, difference) {
        list(unit = unit_suffix_for(k$unit), digits = k$digits,
             modes = comparison_descriptions(k$comparisons, k$unit, k$digits))
      })
    ) |>
    # The title names the chosen main group and subgroup, as in a country_chart(),
    # and comparing with the base year, the base year (the same for the measures of a
    # contrast chart)
    add_chart_layout(title, s$ids, modes = comparison_layouts(s$comparisons))
  
  country_years_block(s, chart, var, var_label, ...)
}

# What a country_lines_chart(), a country_contrast_chart(), a country_heatmap() and a
# country_contrast_heatmap() share, as they show the values of the countries over the
# years with the same controls (see there, which describe the arguments): the checks
# of the arguments, and
# in a list, what the parts of the chart need: the ids of its elements (`ids`, see
# country_ids()), its `columns` (`var` without the names), the names of its y axis by
# column (`axis_name`), its `data` (see country_data()), its `unit`, what follows the
# values in the tooltip and in the description for screen readers (`unit_suffix`, see
# unit_suffix_for()) and how many decimals they have there at most
# (`fraction_digits`), as in a country_chart(); the names of the countries in the
# order it lists them, those of `first` (by their codes) first (`order`, see
# country_order()), and the name of the country `highlight` (by its code; NULL if it's
# NULL); and whether it switches between the values and comparing them
# (`switchable`), the comparisons it offers then (`comparisons`, see
# chart_comparisons()), whether by their differences as well (`differences`), and
# with the previous year (`previous`), what it shows at first (`display`), the
# base year at first (`base_year`), and whether its main group dropdown offers the
# total spending (`total`, see country_filters()).
# With a `reference` (a country's code), as in a country_contrast_chart() or a
# country_contrast_heatmap(), the chart shows the reference's values contrasted with
# those of each other country, by the
# measure chosen, at first `contrast`, and compares each measure by its own method
# (see country_contrast_chart()): the names of the axes (`axis_name`, and those of the
# comparisons with the base year and with the previous year, `relative_axis_name` and
# `previous_axis_name`) are then each a list of the names for the ratios (`ratio`) and
# for the differences (`difference`), and there are no `difference_axis_name` and
# `previous_difference_axis_name`, nor radio buttons of the method (`differences` is
# FALSE). The list then also has the name of the
# reference (`reference`), which `order` leaves out, and for each measure (by
# "ratio" and "difference", in `contrasts`) the names of the y axis of its values by
# column (`axis_name`), the comparisons of its values (`comparisons`: of the ratios by
# their ratios, and of the differences by their differences, under the keys that
# chart_comparisons() gives such comparisons), and their
# `unit` and `digits`: no unit and two decimals for the ratios, as those of the
# comparisons, and for the differences, the unit of the differences of the values
# (see difference_unit()) and one decimal, as the values; and the measure shown at
# first (`contrast`), whose names of the y axis, and unit and decimals
# (`unit_suffix` and `fraction_digits`) are those of the list (but `unit` is still
# that of the values). Its `comparisons` are those of both measures, for their
# titles, the same for both
country_years_setup <- function(var, axis_name, unit, highlight, first, base_year,
                                relative_axis_name, relative_title,
                                difference_axis_name, previous_axis_name,
                                previous_difference_axis_name, previous_title, display,
                                id, reference = NULL, contrast = NULL, total = FALSE) {
  # The chart switches between the values and comparing them, as a category_chart()
  switchable <- !is.null(relative_axis_name)
  if (switchable != !is.null(base_year)) {
    stop("A chart switches between the values and comparing them with a base year ",
         "exactly when it has both `base_year` and `relative_axis_name`")
  }
  # The comparisons of values whose axes these name
  comparisons_of <- \(relative, difference, previous, previous_difference) {
    chart_comparisons(relative, relative_title, difference, previous,
                      previous_difference, previous_title, display)
  }
  if (!is.null(reference)) {
    # Each measure compared by its own method, so there's no other method to name
    stopifnot(is.null(difference_axis_name), is.null(previous_difference_axis_name))
    given <- list(axis_name = axis_name, relative_axis_name = relative_axis_name,
                  previous_axis_name = previous_axis_name)
    for (arg in names(given)) {
      if (!is.null(given[[arg]]) &&
          !(is.list(given[[arg]]) &&
            setequal(names(given[[arg]]), c("ratio", "difference")))) {
        stop("`", arg, "` must be a list of the names for the ratios (`ratio`) and ",
             "for the differences (`difference`) of the values of `reference`")
      }
    }
  }
  columns <- unname(var)
  data <- country_data(columns)
  contrasts <- NULL
  if (is.null(reference)) {
    axis_name <- rep_len(axis_name, length(var))
    comparisons <- comparisons_of(relative_axis_name, difference_axis_name,
                                  previous_axis_name, previous_difference_axis_name)
    unit_suffix <- unit_suffix_for(unit)
    fraction_digits <- 1L
    countries <- data$countries
  } else {
    reference <- unname(c(country_names, group_names)[reference])
    if (anyNA(reference) || length(reference) != 1 || !reference %in% data$countries) {
      stop("No data for the reference country")
    }
    contrasts <- sapply(c("ratio", "difference"), \(k) {
      # By the method of the measure: chart_comparisons() names the comparisons by the
      # ratios, so those of the differences take the keys of the comparisons by the
      # differences
      comparisons <- comparisons_of(relative_axis_name[[k]], NULL,
                                    previous_axis_name[[k]], NULL)
      if (k == "difference" && length(comparisons)) {
        names(comparisons) <- paste0(names(comparisons), "Difference")
      }
      list(axis_name = rep_len(axis_name[[k]], length(var)), comparisons = comparisons,
           unit = if (k == "ratio") "" else difference_unit(unit),
           digits = if (k == "ratio") 2L else 1L)
    }, simplify = FALSE)
    measure <- contrasts[[contrast]]
    axis_name <- measure$axis_name
    comparisons <- c(contrasts$ratio$comparisons, contrasts$difference$comparisons)
    unit_suffix <- unit_suffix_for(measure$unit)
    fraction_digits <- measure$digits
    countries <- setdiff(data$countries, reference)
  }
  list(
    # Without the slider of the year of country_chart(), but if it switches, with
    # that of the base year, and the radio buttons of the comparison
    ids = country_ids(id, year = switchable, compare = switchable,
                      contrast = !is.null(contrasts)),
    columns = columns, axis_name = axis_name, data = data,
    unit = unit, unit_suffix = unit_suffix, fraction_digits = fraction_digits,
    order = country_order(first, countries),
    highlight = if (!is.null(highlight)) country_names[[highlight]],
    switchable = switchable, comparisons = comparisons,
    differences = !is.null(difference_axis_name),
    previous = !is.null(previous_axis_name), display = display, base_year = base_year,
    reference = reference, contrasts = contrasts, contrast = contrast, total = total
  )
}

# Adds the data hook `hook` (the name of its code in js/country.js) of a chart of the
# countries over the years (see country_years_setup() for `s`), which draws, with
# what the lines of a country_lines_chart() and the cells of a country_heatmap()
# share (see kiadas.countryYears() there), the values of the countries s$order$all
# (in that order) for the category chosen with the dropdowns (the main group itself if
# the subgroup dropdown is at "Összes"), in the column chosen with the radio buttons
# (or in the only one of s$columns), over the years with a value for the category in
# the column for any country, with the y axis named after the column, in s$axis_name.
# In a chart that switches between the values and comparing them, the radio buttons
# s$ids$mode choose what it shows, and with s$differences, the radio buttons
# s$ids$method choose between the ratios and the differences, as in a
# category_chart() (see kiadas.comparison() in js/kiadas.js). Comparing with the base
# year, the values are compared with the country's value in the year chosen with the
# slider s$ids$base among the years of the x axis, at first s$base_year, which is also
# shown beside the slider, and kept in its data-year attribute, for the title. The
# data of the hook that differ then (`modes`, by the key of each comparison: see
# kiadas.modeData() in js/kiadas.js) are the names of the y axis by column
# (`axisNames`), the `unit` and the `digits` of the values in the tooltip (see
# compared_values()), and `compared` of the comparison, a function of whether it's
# with the base year (`base`) and whether it's by the differences (`difference`).
# In a country_contrast_chart() or a country_contrast_heatmap(), the values drawn are
# the reference's contrasted with those of each country, by the measure chosen with
# the radio buttons s$ids$contrast (see kiadas.contrast() in js/kiadas.js), over the
# years with a value of the reference and of another country, and compared, while
# they're compared, by the method of the measure (see country_contrast_chart()). The
# data of the hook that differ by the measure (`contrasts`, by its key: see
# kiadas.viewData()) are then those of its values: the names of the y axis by column,
# their unit and decimals (see country_years_setup()), and `compared` of the values
# as if they were the comparisons by the differences (`difference`) or by the ratios
# (with `base` NA); and their `modes`, which take the place of the others. The data
# of the hook end with `data`, those of its own chart. The chart tells its other
# parts what it shows, as a category_chart() does (see kiadas.showView())
add_country_years <- function(chart, s, hook, compared, data) {
  # The data that differ by the comparison, of values in `unit` with `digits`
  # decimals, whose axes `comparisons` name
  modes_of <- \(comparisons, unit, digits = 1L) {
    per_comparison(comparisons, \(m, base, difference) {
      c(list(axisNames = as.list(setNames(rep_len(m$axis, length(s$columns)), s$columns))),
        compared_values(difference, unit, digits), compared(base, difference))
    })
  }
  contrasts <- per_contrast(s$contrasts, \(k, difference) {
    c(list(axisNames = as.list(setNames(k$axis_name, s$columns)),
           unit = unit_suffix_for(k$unit), digits = k$digits),
      compared(NA, difference),
      list(modes = modes_of(k$comparisons, k$unit, k$digits)))
  })
  modes <- if (is.null(contrasts)) modes_of(s$comparisons, s$unit)
  htmlwidgets::onRender(chart, hook,
    data = c(
      list(
        mainId = s$ids$main, subId = s$ids$sub,
        columnId = if (length(s$columns) > 1) s$ids$var, columns = as.list(s$columns),
        axisNames = as.list(setNames(s$axis_name, s$columns)),
        valuesId = s$data$values_id, groupMembers = s$data$members,
        countries = as.list(s$order$all),
        # The position of each of them among the countries of the data
        positions = as.list(match(s$order$all, s$data$countries) - 1L)
      ),
      if (s$switchable) {
        c(list(modeId = s$ids$mode, methodId = if (s$differences) s$ids$method,
               baseId = s$ids$base, year = as.character(s$base_year)),
          if (!is.null(modes)) list(modes = modes))
      },
      if (!is.null(contrasts)) {
        list(contrastId = s$ids$contrast,
             # The position of the reference among the countries of the data
             reference = match(s$reference, s$data$countries) - 1L,
             contrasts = contrasts)
      },
      data
    ))
}

# The HTML of the chart of the countries over the years `chart` (see
# country_years_setup() for `s`), of the columns `var`, as country_block() makes it
# (which `...` go to): after the controls of country_filters(), at first at
# Egészségügy as a whole, as in a country_chart(), with the radio buttons of the
# columns labelled `var_label`, in a country_contrast_chart() or a
# country_contrast_heatmap() the radio buttons of the measure of the contrast,
# labelled `contrast_label`, at first at s$contrast (the data files then have the unit
# of the measure shown, and are also named after it), and in a chart that switches
# between the values and comparing them, the controls of the comparison, at first at
# s$display (while it
# compares them, its data files have the unit of the values compared: see
# comparison_downloads())
country_years_block <- function(s, chart, var, var_label, contrast_label = NULL, ...) {
  # The radio buttons that the data files are named after (see add_download_menu()),
  # and comparing by the differences, those of the method, if the chart has them
  choice_id <- c(if (length(var) > 1) s$ids$var, s$ids$contrast)
  downloads <- \(comparisons, unit) {
    comparison_downloads(comparisons, unit, choice_id, if (s$differences) s$ids$method)
  }
  country_block(
    country_filters(s$ids, s$data$categories, s$data$categories[code == "GF07", label],
                    var, var_label, switchable = s$switchable,
                    differences = s$differences, previous = s$previous,
                    display = s$display, contrast = s$contrast,
                    contrast_label = contrast_label, total = s$total),
    chart, s$ids, s$data, s$unit, var, choice_id = choice_id,
    modes = if (is.null(s$contrasts)) downloads(s$comparisons, s$unit),
    contrasts = per_contrast(s$contrasts, \(k, difference) {
      list(unit = k$unit, modes = downloads(k$comparisons, k$unit))
    }),
    ...
  )
}

# The lines of a country_lines_chart() or a country_contrast_chart() (see there, and
# country_years_setup() for `s`), of the values that add_country_years() draws: a line
# for each of the countries s$order$all (in the order of the series), with a gap where
# it has no value. Each line
# switched on in the legend has a colour of its own: that of the country s$highlight
# (if any) is orange, as its bar in add_country_bars(), and each of the others takes
# the first colour of chart_palette (without the orange) that no other line shown
# has, and keeps it while it's shown, so that the lines shown differ in colour
# however they're switched on and off (as long as there are colours enough: beyond
# that, the colours are taken again, in turn). Comparing the values, the y axis of
# the ratios needn't include 0, as they're compared with 1 (`scale`), nor does that
# of the contrasts by their ratios. While the lines are ratios, comparing the values
# by their ratios, or in a contrast chart, contrasting them so (and comparing those,
# by their ratios too), the y axis reaches 1, where the two are on a par (or haven't
# changed), which a line in the colour of the axes marks off in place of the line of
# the x axis (`markOne`: see one_line_series, and kiadas.markOne() in js/kiadas.js).
# The values and their differences are marked off at 0 by the x axis itself, as
# their y axis includes 0
add_country_lines <- function(chart, s) {
  highlight_color <- "#ff994d"
  add_country_years(chart, s, "kiadas.countryLines",
                    \(base, difference) list(scale = !difference, markOne = !difference),
                    list(highlight = s$highlight, highlightColor = highlight_color,
                         palette = as.list(setdiff(chart_palette, highlight_color))))
}

# The filters and the heatmap of how much each country spent on a category of COFOG
# over the years, by Eurostat's accrual-based data (type "actual_cofog") in RawData,
# in the column `var`: a row for each country (or group of countries: see
# group_names), labelled by its name, and a column for each year with data for the
# category, with each cell coloured by the country's value in the year (see
# add_country_heatmap()), `axis_name` on the y axis, as it tells what the colours
# show, and `unit` (unless it's "") after the values in the tooltip (with "%", the
# colour scale ends at 100 at most: see add_country_heatmap()). Where a country
# has no value, its cell is left empty (its whole row, if it has none for the
# category). The category is chosen with two dropdowns, as in country_chart() (at
# first Egészségügy as a whole). If `var` has several columns, the chart shows the
# one chosen with radio buttons labelled `var_label`, which offer them by their
# names (the first one at first), and `axis_name` may give a different name for
# each; the columns relative to the main group only while a subgroup is chosen, as
# in country_chart(). The rows of `top` (by their codes) come first, from the top,
# in their order, and the others after them, in alphabetical order, as in the legend
# of a country_lines_chart(), and the name of the country `highlight` (by its code;
# none if NULL) is in bold, as in a country_chart(). The rows are as tall as those
# of a category_chart() on average. The chart has no title if `title` is NULL, else
# `title` followed by the names of the main group and of the subgroup (unless it's
# "Összes"), as in category_chart(). With `total = TRUE`, the main group dropdown
# also offers the total spending, as in a country_chart() (see there).
# With a `base_year` and `relative_axis_name`, the chart switches between the values
# and comparing them, with the base year or (with `previous_axis_name`) with the
# previous year, by their ratios or (with `difference_axis_name`) by their
# differences, with the same controls, titles, names of the y axis (which tell what
# the colours show) and units as a country_lines_chart() with those (see there,
# which describes these arguments and `display`), and the cells are then coloured by
# the comparisons, as in the heatmap of a category_chart() (see
# add_country_heatmap()). As in category_chart(), each call has its own element ids
# (made from `id`, which by default tells what it compares, so that the charts of
# the same column don't share them), and the chart is only drawn once it comes near
# the viewport, then starting from the current choices of its controls. The helpers
# below (country_heatmap_block(), which it shares with a country_contrast_heatmap(),
# and add_country_heatmap()), what it shares with a country_lines_chart() (see
# country_years_setup()), and the helpers of country_chart() and of category_chart()
# make its parts
country_heatmap <- function(var, axis_name, unit, title = NULL, var_label = NULL,
                            highlight = "HU",
                            top = c(highlight, "EU27", "EU15", "EU11", "V4"),
                            base_year = NULL, relative_axis_name = NULL,
                            relative_title = title, difference_axis_name = NULL,
                            previous_axis_name = NULL,
                            previous_difference_axis_name = NULL, previous_title = title,
                            display = c("value", "relative", "previous"), total = FALSE,
                            id = paste0(var[[1]], "_country_heatmap",
                                        if (!is.null(relative_axis_name)) "_switch",
                                        if (!is.null(difference_axis_name)) "_difference",
                                        if (!is.null(previous_axis_name)) "_previous")) {
  display <- match.arg(display)
  s <- country_years_setup(var, axis_name, unit, highlight, top, base_year,
                           relative_axis_name, relative_title, difference_axis_name,
                           previous_axis_name, previous_difference_axis_name,
                           previous_title, display, id, total = total)
  country_heatmap_block(s, title, var, var_label)
}

# The filters and the heatmap of how Hungary's spending on a category of COFOG
# compared with that of each other country (or group of countries: see group_names)
# over the years, as the lines of a country_contrast_chart() show it (see there), in
# the column `var`: a row for each country but `reference` (by its code), labelled by
# its name, and a column for each year with a value of the reference and of any other
# country, with each cell coloured by the reference's value in the year contrasted
# with the country's, by their ratio or by their difference, as radio buttons
# labelled `contrast_label` choose, at first `contrast`. Where either has no value (or
# for the ratio, the country's value isn't positive), the cell is left empty. As the
# contrasts compare two values, the cells are coloured as those of a country_heatmap()
# that compares the values (see add_country_heatmap()): the ratios on a log scale,
# from red at 1/2 (the reference's value is half the country's) through light grey at
# 1 (the two are on a par) to blue at 2 (twice the country's), and the differences on
# a linear scale symmetric around 0, with the values beyond in the colours at the
# ends. The rows of `top` (by their codes) come first, from the top, in their order,
# and the others after them, in alphabetical order, as in a country_heatmap(), and no
# row is highlighted. Its other controls, and what they do, are those of a
# country_contrast_chart() (see there, which describes the other arguments), but
# comparing the contrasts with a base year or with the previous year, the cells are
# coloured as those of a country_heatmap() compared by the method of the measure. The
# helpers of a country_heatmap() (country_heatmap_block() and add_country_heatmap())
# and what it shares with a country_contrast_chart() (see country_years_setup()) make
# its parts
country_contrast_heatmap <- function(var, axis_name, unit, title = NULL, var_label = NULL,
                                     reference = "HU",
                                     top = c("EU27", "EU15", "EU11", "V4"),
                                     contrast = c("ratio", "difference"),
                                     contrast_label = "Magyarország összevetése:",
                                     base_year = NULL, relative_axis_name = NULL,
                                     relative_title = title, previous_axis_name = NULL,
                                     previous_title = title,
                                     display = c("value", "relative", "previous"),
                                     total = FALSE,
                                     id = paste0(var[[1]], "_country_contrast_heatmap",
                                                 if (!is.null(relative_axis_name)) {
                                                   "_switch"
                                                 },
                                                 if (!is.null(previous_axis_name)) {
                                                   "_previous"
                                                 })) {
  contrast <- match.arg(contrast)
  display <- match.arg(display)
  # As in a country_contrast_chart(), without the names of the axes of the comparisons
  # by the differences, as each measure is compared by its own method
  s <- country_years_setup(var, axis_name, unit, NULL, top, base_year,
                           relative_axis_name, relative_title, NULL,
                           previous_axis_name, NULL, previous_title, display, id,
                           reference = reference, contrast = contrast, total = total)
  country_heatmap_block(s, title, var, var_label, contrast_label = contrast_label)
}

# The HTML of a country_heatmap() or a country_contrast_heatmap() (see there, and
# country_years_setup() for `s`), titled `title`, of the columns `var` (chosen with
# radio buttons labelled `var_label`, if there are several), as country_years_block()
# makes it (which `...` go to)
country_heatmap_block <- function(s, title, var, var_label, ...) {
  # The names of the rows, from the top (in a contrast heatmap, without the reference,
  # which has no row). They're also the rows' values on the y axis, by which the data
  # files and the description for screen readers name the rows
  rows <- s$order$all
  row_names <- as.list(setNames(rows, rows))
  
  chart <- e_chart(elementId = s$ids$chart)
  # A row for each cell, which add_country_heatmap() fills in (and the years of the x
  # axis), as add_download_menu() and add_chart_description() read the row and the
  # year of a cell of a heatmap from its row of data, as an object
  chart$x$opts$dataset <- list(list(
    dimensions = list(list(name = "yearchr", type = "ordinal"),
                      list(name = "country", type = "ordinal"),
                      list(name = "value", type = "number")),
    source = list()
  ))
  # The cells line the axes, which would only show beside the empty ones, as in
  # add_category_heatmap()
  chart$x$opts$xAxis <- list(list(type = "category", boundaryGap = TRUE,
                                  axisLine = list(show = FALSE)))
  # Every row is labelled, the highlighted one (if any) in bold, as in a
  # country_chart(). The name of the axis starts above the rows, as in
  # add_category_heatmap()
  chart$x$opts$yAxis <- list(list(
    type = "category", data = as.list(rows), inverse = TRUE, name = s$axis_name[[1]],
    nameLocation = "start", nameTextStyle = list(align = "left"),
    axisLine = list(show = FALSE), axisTick = list(show = FALSE),
    axisLabel = c(list(interval = 0), highlight_axis_labels(s$highlight))
  ))
  # White lines between the cells, and dark ones around the highlighted cell, as in
  # add_category_heatmap()
  chart$x$opts$series <- list(list(
    id = "heatmap", type = "heatmap",
    encode = list(x = "yearchr", y = "country", value = "value"),
    itemStyle = list(borderColor = "#fff", borderWidth = 1),
    emphasis = list(itemStyle = list(borderColor = "#333", borderWidth = 1.5))
  ))
  chart <- chart |>
    # ECharts shrinks the plot so that the names of the countries end within these
    # bounds, 10px from the left edge, as the title
    e_grid(left = 10, outerBounds = list(left = 10, right = 0, top = 0, bottom = 0)) |>
    # The year, then the country and its value, as in the tooltip of
    # add_category_heatmap(): kept within the chart, with its lines wrapped, all from
    # the data of the cell, which with a dataset is the whole data row as an object
    e_tooltip(trigger = "item", confine = TRUE, extraCssText = "white-space: normal;",
              formatter = line_tooltip(s$fraction_digits, s$unit_suffix,
                                       value = "value.value", title = "value.yearchr",
                                       label = "value.country")) |>
    add_chart_frame() |>
    add_country_heatmap(s, heatmap_sizes) |>
    # In a contrast heatmap, in the unit and with the decimals of the measure shown,
    # as in a country_contrast_chart()
    add_chart_description(
      "Hőtérkép", s$unit_suffix, s$fraction_digits, row_names,
      rows_name = "országok és országcsoportok",
      modes = if (is.null(s$contrasts)) comparison_descriptions(s$comparisons, s$unit),
      contrasts = per_contrast(s$contrasts, \(k, difference) {
        list(unit = unit_suffix_for(k$unit), digits = k$digits,
             modes = comparison_descriptions(k$comparisons, k$unit, k$digits))
      })
    ) |>
    # The title names the chosen main group and subgroup, as in a country_chart(),
    # and comparing with the base year, the base year (the same for the measures of a
    # contrast heatmap)
    add_chart_layout(title, s$ids, row_height = heatmap_sizes$row,
                     min_plot_height = heatmap_sizes$plot,
                     modes = comparison_layouts(s$comparisons))
  
  country_years_block(s, chart, var, var_label, row_names = row_names, ...)
}

# The cells of a country_heatmap() or a country_contrast_heatmap() (see there, and
# country_years_setup() for `s`), of the values that add_country_years() draws (in a
# contrast heatmap, the contrasts): in the rows of the countries s$order$all
# (the categories of the y axis), a cell for each year in which the country has a
# value. The cells are coloured by their values, along viridis from light (the
# smallest) to dark (the largest), on a linear scale from the 5th to the 95th
# percentile of the values shown, with the values beyond in the colours at the ends:
# over the whole range, a few extreme values (as Ireland's economic affairs in 2010,
# when it rescued its banks) would leave the others barely told apart. The range is
# widened to the 5 ticks of the colour scale beside the plot (see
# kiadas.colorScale()), spaced evenly by the least of 1, 1.5, 2, 2.5, 3, 4, 5, 6 and
# 8 times a power of 10 that lets them cover it from a multiple of the step. With
# a `unit` of "%", the values are percentages of a whole (of the GDP, of the total
# spending or of the main group's spending), which a category's spending doesn't
# exceed, so the ticks don't go beyond 100: the range is cut off there, and the
# ticks start from a multiple of the step low enough for them to end at 100 at
# most. (A part larger than its whole, as when the other parts are negative, then
# takes the colour at the top end, as the values beyond the range do.) As in
# add_category_heatmap(), the colours run in pieces 1/64 of the scale wide, each in
# the colour of its middle (see sequential_colors), and the scale is `sizes$scale`
# px tall. The pieces and the ticks are worked out by kiadas.sequentialColoring()
# (in js/kiadas.js), which add_category_heatmap() also uses. While the chart compares
# the values (see add_country_years()), the cells are coloured by the comparisons as
# in add_category_heatmap(): the ratios on a log scale, from red through light grey
# (no change) to blue (see diverging_colors), from 1/2 to 2 for the base year, or
# from 0.8 to 1.25 for the previous year (see ratio_scales), and the differences on a
# linear scale symmetric around 0 (see kiadas.divergingColoring() in js/kiadas.js), as
# the data that differ then say (`linear` and `ratioScale`, as in
# add_category_heatmap()). The contrasts of a country_contrast_heatmap() compare two
# values themselves, so its cells are always coloured so: the contrasts as the
# comparisons with the base year by the same method (the ratios from 1/2 to 2, and
# the differences on a linear scale), and their comparisons as those of the values
# (see kiadas.countryHeatmap() in js/country.js). Its data then have none of the
# colours of the values themselves
add_country_heatmap <- function(chart, s, sizes) {
  # Its pieces are set in js/country.js, before any cell is drawn. Its own legend
  # can't label a gradient between its ends, so it's hidden, as in
  # add_category_heatmap()
  chart$x$opts$visualMap <- list(list(
    type = "piecewise", show = FALSE, seriesIndex = 0, dimension = "value"
  ))
  contrasted <- !is.null(s$contrasts)
  add_country_years(chart, s, "kiadas.countryHeatmap",
                    # The contrasts themselves (with `base` NA: see add_country_years())
                    # as the comparisons with the base year
                    \(base, difference) {
                      comparison_coloring(is.na(base) || base, difference, s$columns)
                    },
                    c(if (!contrasted) {
                        list(colors = as.list(sequential_colors$colors),
                             # The largest tick there may be (see above)
                             scaleMax = if (s$unit == "%") 100)
                      },
                      list(scale = c(list(height = sizes$scale),
                                     if (!contrasted) list(stops = sequential_colors$stops))),
                      # The colours of the comparisons, and of the bar of their scale,
                      # and the scale of the ratios to the base year
                      if (s$switchable || contrasted) {
                        list(divergingColors = as.list(diverging_colors$colors),
                             divergingStops = diverging_colors$stops,
                             ratioScale = ratio_scales$base)
                      }))
}

# The filters and the stacked column chart of what each country's spending was made
# up of in a year, by Eurostat's accrual-based data (type "actual_cofog") in RawData,
# in the column `var`: a column for each country (or group of countries: see
# group_names) switched on in the legend of the countries, with the parts of the
# whole chosen with a dropdown stacked in it (see add_country_stacks()): the main
# groups of COFOG for "Összes" (at first), else the subgroups of the chosen main
# group. The year is chosen with a slider, as in country_chart() (at first the last
# year with data for the most of the countries shown at first). If `var` has several
# columns, the chart plots the one chosen with radio buttons labelled `var_label`,
# which offer them by their names (the first one at first), and `axis_name` may give
# a different name for each (on the y axis); the columns relative to the main group
# (named ...Parent, like propParent) only while a main group is chosen. So a column
# adds up to 100% in the column relative to the whole whose parts it shows (prop for
# "Összes", propParent for a main group), but only to the whole's share in the
# others (as of the GDP). `unit` (unless it's "") follows the values in the tooltip,
# and with `unit = "%"`, the y axis ends at 100 at most, unless the columns reach
# above it (see percent_axis_max()). Below the chart are two legends: that of the
# parts, and that of all the countries, which switches them on and off, at first
# only `shown` (by their codes), as in a country_lines_chart(): `shown` come first,
# in their order, and the others after them, in alphabetical order, and the columns
# follow the same order. The name of the country `highlight` (by its code; none if
# NULL) is in bold, in the legend and below its column, as in a country_chart(). The
# chart has no title if `title` is NULL, else `title` followed by the name of the
# main group (unless it's "Összes") and the year. As in category_chart(), each call
# has its own element ids (made from `id`), and the chart is only drawn once it comes
# near the viewport, then starting from the current choices of its controls. What it
# shares with a country_grouped_chart() (country_parts_setup()), add_country_stacks(),
# and the helpers of country_chart() and of category_chart() make its parts
country_stack_chart <- function(var, axis_name, unit, title = NULL, var_label = NULL,
                                highlight = "HU",
                                shown = c(highlight, "EU27", "EU15", "EU11", "V4"),
                                id = paste0(var[[1]], "_country_stack")) {
  s <- country_parts_setup(var, axis_name, unit, highlight, shown, id)
  
  # A stacked series for each category (in the order of the codes, so the parts
  # are stacked in that order, from the bottom up), which add_country_stacks() fills
  # in for the parts shown, and one without data for each country, which give the
  # legend of the countries its names (as in add_plan_actual_colors()), in a grey
  # that tells only whether they're switched on, as the columns aren't coloured by
  # country. (Without the categories of the x axis, which add_country_stacks() adds
  # at once, as an empty list of them here would make echarts4r's e_x_axis() warn.)
  # Hovering a part, or its name in the legend, highlights it in every column
  chart <- e_chart(elementId = s$ids$chart)
  chart$x$opts$xAxis <- list(list(type = "category"))
  chart$x$opts$series <- c(
    lapply(s$data$categories$label, \(label) list(
      name = label, type = "bar", stack = "total", data = list(),
      emphasis = list(focus = "series")
    )),
    lapply(s$countries, \(name) list(name = name, type = "line", data = list(),
                                     color = "#6d6e73"))
  )
  # The legend of the parts, which add_country_stacks() lists, and that of the
  # countries, with a small circle for each, and the name of `highlight` in bold
  chart$x$opts$legend <- list(
    list(data = list()),
    list(
      data = lapply(s$countries, \(name) c(
        list(name = name),
        if (identical(name, s$highlight)) list(textStyle = list(fontWeight = "bold"))
      )),
      selected = as.list(setNames(rep(FALSE, length(s$others)), s$others)),
      icon = "circle", itemWidth = 10, itemHeight = 10
    )
  )
  chart <- chart |>
    # Formatted by add_country_stacks()
    e_tooltip(trigger = "item", confine = TRUE, extraCssText = "white-space: normal;") |>
    e_y_axis(name = s$axis_name[[1]], max = percent_axis_max(unit, stacked = TRUE),
             # As in add_part_lines(), negative parts too small to see don't run the
             # axis down to -20
             min = if (unit == "%") htmlwidgets::JS("kiadas.stackMin"),
             axisLabel = list(formatter = axis_number_label)) |>
    add_chart_frame(x_name = "Ország") |>
    # ECharts shrinks the plot so that the labels of the x axis (see below) end
    # within these bounds, which leave room for a legend of one line and the credit
    # below them (add_chart_layout() moves them up by the room for the legends)
    e_grid(outerBounds = list(left = 0, right = 0, top = 0, bottom = 45))
  # Every country is labelled, the highlighted one in bold, as in a country_chart()
  # (vertically if the names don't fit: see add_country_stacks())
  chart$x$opts$xAxis[[1]]$axisLabel <- modifyList(
    chart$x$opts$xAxis[[1]]$axisLabel,
    c(list(interval = 0), highlight_axis_labels(s$highlight))
  )
  chart <- chart |>
    add_country_stacks(s$ids, s$data, s$parts, s$columns, s$axis_name, s$countries,
                       s$year, s$unit_suffix, s$fraction_digits) |>
    add_chart_description("Halmozott oszlopdiagram", s$unit_suffix, s$fraction_digits) |>
    # The title names the chosen main group, as that of a plan_actual_chart(), and
    # the year. (category_names, which the names are taken from, has the same COFOG
    # categories, as in a country_chart())
    add_chart_layout(title, s$ids, second = FALSE, year_label = "")
  
  country_block(
    country_filters(s$ids, s$data$categories, "Összes", var, var_label, s$years,
                    s$year, parts = TRUE),
    chart, s$ids, s$data, unit, var
  )
}

# What a country_stack_chart() and a country_grouped_chart() share, as they show the
# parts of a whole for each country in a year, with the same controls (see there,
# which describe the arguments): in a list, what the parts of the chart need: the ids
# of its elements (`ids`, see country_ids(), without the subgroup dropdown of a
# country_chart()), its `columns` (`var` without the names), the names of its y axis
# by column (`axis_name`), its `data` (see country_data()), its `unit`, what follows
# the values in the tooltip and in the description for screen readers (`unit_suffix`,
# see unit_suffix_for()) and how many decimals they have there at most
# (`fraction_digits`), as in a country_chart(); the names of the countries in the
# order of the legend of the countries, those of `shown` (by their codes) first, in
# their order, then the others, in alphabetical order (`countries`, see
# country_order()), and those of the others, which the legend switches off at first
# (`others`); the name of the country `highlight` (by its code; NULL if it's NULL);
# the parts of each whole that the dropdown offers, by its choices (`parts`, their
# labels), in the order of their codes: "Összes" first, made up of the main groups,
# then each main group with subgroups, made up of them; and the years that the slider
# offers at first (`years`), those with data for any of the countries shown at first,
# for the main groups, in the first column, and the year it's at first (`year`), the
# last one with data for the most of them, as the latest years may only have data for
# a few (as in country_chart())
country_parts_setup <- function(var, axis_name, unit, highlight, shown, id) {
  columns <- unname(var)
  data <- country_data(columns)
  ordered <- country_order(shown, data$countries)
  categories <- data$categories
  mains <- categories[code == main]
  parts <- c(
    list("Összes" = mains$label),
    setNames(lapply(mains$code, \(m) categories[main == m & code != m, label]),
             mains$label)
  )
  parts <- parts[lengths(parts) > 0]
  
  positions <- match(ordered$first, data$countries)
  by_part <- lapply(data$values[parts[["Összes"]]], `[[`, columns[[1]])
  years <- sort(unique(unlist(lapply(by_part, names))), method = "radix")
  counts <- vapply(years, \(year) {
    has_value <- lapply(by_part, \(by_year) {
      values <- by_year[[year]]
      if (is.null(values)) rep(FALSE, length(positions)) else !is.na(values[positions])
    })
    sum(Reduce(`|`, has_value))
  }, 0L)
  
  list(ids = country_ids(id, sub = FALSE), columns = columns,
       axis_name = rep_len(axis_name, length(var)), data = data, unit = unit,
       unit_suffix = unit_suffix_for(unit), fraction_digits = 1L,
       countries = ordered$all, others = setdiff(data$countries, ordered$first),
       highlight = if (!is.null(highlight)) country_names[[highlight]],
       parts = parts, years = years[counts > 0], year = max(years[counts == max(counts)]))
}

# The columns of a country_stack_chart() (see there), with the ids `ids` (see there),
# from `data` (see country_data()): a column for each of the countries named
# `countries` (in their order) that is switched on in the legend of the countries
# and has a value for a part in the year chosen with the slider, made up of the
# parts of the whole chosen with the dropdown (by its choices, their labels in
# `parts`), stacked from the bottom up in their order, in the column chosen with the
# radio buttons (or in the only one of `columns`). The y axis is named after the
# column, in `axis_name`. The parts are coloured in the order of the stack, as in
# add_part_legend(), which also lists them in the legend so, from the top of the
# stack down. The slider offers the years with a value for a part in the column for
# a country switched on (or, if none is, for any country), and when the choices
# change, it keeps its year, or moves to the nearest one offered, as in
# add_country_bars() (which also tells how the year is shown, and kept for the
# title), starting from `year`. The names of the countries are written below their
# columns horizontally if the widest fits in a column, else vertically. The tooltip
# shows the hovered part of a column, as that of the stacked areas of a
# category_chart(): the country and the year, then the part, and its value followed
# by `unit_suffix`, with at most `fraction_digits` decimals (or two significant
# digits if that's more precise)
add_country_stacks <- function(chart, ids, data, parts, columns, axis_name, countries,
                               year, unit_suffix, fraction_digits) {
  htmlwidgets::onRender(chart, "kiadas.countryStacks",
    data = list(
      mainId = ids$main, columnId = if (length(columns) > 1) ids$var, yearId = ids$base,
      year = year, columns = as.list(columns),
      axisNames = as.list(setNames(axis_name, columns)),
      parts = lapply(parts, as.list), labels = as.list(data$categories$label),
      countries = as.list(countries),
      # The position of each country among the countries of `data`
      positions = as.list(match(countries, data$countries) - 1L),
      valuesId = data$values_id, groupMembers = data$members,
      palette = as.list(chart_palette),
      unit = unit_suffix, digits = fraction_digits
    ))
}

# The filters and the grouped column chart of what each country's spending was made
# up of in a year, as a country_stack_chart() shows it (see there, which describes the
# controls, what they choose at first, the legend of the countries and the arguments),
# but with the parts side by side rather than stacked: a group of bars for each part
# of the whole chosen with the dropdown (the main groups of COFOG for "Összes", at
# first, else the subgroups of the chosen main group), with a bar in it for each
# country (or group of countries: see group_names) switched on in the legend of the
# countries, in the order of that legend, each in a colour of its own (see
# add_country_grouped_bars()). The bars of a group touch, and the groups are a little
# apart. Below the chart are the same two legends as below a country_stack_chart():
# that of the parts of the chosen whole, which switches them on and off (all of them
# are on at first, and a part switched off has no group), with a small grey circle for
# each, as the bars aren't coloured by part, and that of all the countries, in the
# colours of their bars. So the countries can be compared part by part, each part
# from 0, which the columns of a country_stack_chart() only allow for the bottom
# part, but a country's bars don't add up to its whole. `unit` (unless it's "")
# follows the values in the tooltip,
# which shows those of all the countries in the hovered group, and with `unit = "%"`,
# the y axis ends at 100 at most, unless a bar reaches above it (see
# percent_axis_max()). The names of the parts label the groups below the plot, out of
# the way of the bars below 0, and the line of 0 is drawn across the plot instead, as
# in a waterfall chart (see waterfall_frame()). The chart has no title if `title` is
# NULL, else `title` followed by the name of the main group (unless it's "Összes")
# and the year, as in a country_stack_chart(). As in category_chart(), each call has
# its own element ids (made from `id`), and the chart is only drawn once it comes near
# the viewport, then starting from the current choices of its controls. What it shares
# with a country_stack_chart() (country_parts_setup()), add_country_grouped_bars(),
# and the helpers of country_chart() and of category_chart() make its parts
country_grouped_chart <- function(var, axis_name, unit, title = NULL, var_label = NULL,
                                  highlight = "HU",
                                  shown = c(highlight, "EU27", "EU15", "EU11", "V4"),
                                  id = paste0(var[[1]], "_country_grouped")) {
  s <- country_parts_setup(var, axis_name, unit, highlight, shown, id)
  
  # A series of bars for each country, in the order of the legend, so that its bars
  # come in that order in each group, which add_country_grouped_bars() fills in for
  # the countries shown, and colours: the bars of a group touch (barGap), and the
  # groups are 20% of their width apart (barCategoryGap, which ECharts takes from any
  # of the series). Hovering a bar, or the name of its country in the legend,
  # highlights the country's bars in every group. Then one without data for each
  # category, which give the legend of the parts its names, in a grey that tells only
  # whether they're switched on, as the countries of a country_stack_chart() have. After
  # them, a series of no data, which the legends don't list (so it can't be switched
  # off), with the line of 0 across the plot, over the bars, in the colour of the line
  # of the y axis, neither highlighted nor faded with them (as one_line_series), since
  # the labels of the x axis stay at the bottom of the plot, without its line and
  # ticks, as in a waterfall chart (see waterfall_frame()). (Without the categories of
  # the x axis, which add_country_grouped_bars() adds at once, as an empty list of them
  # here would make echarts4r's e_x_axis() warn)
  chart <- e_chart(elementId = s$ids$chart)
  chart$x$opts$xAxis <- list(list(type = "category",
                                  axisLine = list(show = FALSE, onZero = FALSE),
                                  axisTick = list(show = FALSE)))
  chart$x$opts$series <- c(
    lapply(s$countries, \(name) list(
      name = name, type = "bar", data = list(), barGap = "0%", barCategoryGap = "20%",
      emphasis = list(focus = "series")
    )),
    lapply(s$data$categories$label, \(label) list(name = label, type = "line",
                                                  data = list(), color = "#6d6e73")),
    list(list(
      id = "zero", type = "line", data = list(), silent = TRUE,
      markLine = list(data = list(list(yAxis = 0)), symbol = "none", silent = TRUE,
                      animation = FALSE, label = list(show = FALSE),
                      emphasis = list(disabled = TRUE),
                      blur = list(lineStyle = list(opacity = 1)),
                      lineStyle = list(color = "#6e7079", type = "solid", width = 1))
    ))
  )
  # The legend of the parts, which add_country_grouped_bars() lists, with a small
  # circle for each, and that of the countries, in the colours of their bars, with the
  # name of `highlight` in bold, as in a country_stack_chart()
  chart$x$opts$legend <- list(
    list(data = list(), icon = "circle", itemWidth = 10, itemHeight = 10),
    list(
      data = lapply(s$countries, \(name) c(
        list(name = name),
        if (identical(name, s$highlight)) list(textStyle = list(fontWeight = "bold"))
      )),
      selected = as.list(setNames(rep(FALSE, length(s$others)), s$others))
    )
  )
  chart <- chart |>
    # Formatted by add_country_grouped_bars(), for the hovered group: kept within the
    # chart, with its lines wrapped, as the tooltip of the lines in
    # add_category_lines()
    e_tooltip(trigger = "axis", axisPointer = list(type = "shadow"), confine = TRUE,
              extraCssText = "white-space: normal;") |>
    e_y_axis(name = s$axis_name[[1]], max = percent_axis_max(unit),
             # As in a country_stack_chart(), negative values too small to see don't
             # run the axis down
             min = htmlwidgets::JS("kiadas.stackMin"),
             axisLabel = list(formatter = axis_number_label)) |>
    add_chart_frame(x_name = "Kategória") |>
    # Room for a legend of one line and the credit below the labels of the x axis,
    # which add_chart_layout() moves up by the room for the legends, as in a
    # country_stack_chart()
    e_grid(outerBounds = list(left = 0, right = 0, top = 0, bottom = 45))
  # Every group is labelled, vertically, as in a waterfall chart (the data hook also
  # breaks the long names of the parts into lines)
  chart$x$opts$xAxis[[1]]$axisLabel <- modifyList(chart$x$opts$xAxis[[1]]$axisLabel,
                                                  list(interval = 0, rotate = 90))
  chart <- chart |>
    add_country_grouped_bars(s) |>
    add_chart_description("Csoportosított oszlopdiagram", s$unit_suffix,
                          s$fraction_digits) |>
    # The title names the chosen main group and the year, as in a
    # country_stack_chart()
    add_chart_layout(title, s$ids, second = FALSE, year_label = "")
  
  country_block(
    country_filters(s$ids, s$data$categories, "Összes", var, var_label, s$years,
                    s$year, parts = TRUE),
    chart, s$ids, s$data, unit, var
  )
}

# The bars of a country_grouped_chart() (see there, and country_parts_setup() for
# `s`): a group for each of the parts of the whole chosen with the dropdown (by its
# choices, their labels in s$parts), in their order, that is switched on in the legend
# of the parts and has a value for a country switched on in the legend of the
# countries in the year chosen with the slider, in the column chosen with the radio
# buttons (or in the only one of s$columns), labelled with its name; and in each group
# a bar for each of the countries s$countries switched on, in their order (that of the
# series), with its place left empty where a country has no value. The legend of the
# parts lists those of the chosen whole, in their order, and each part stays switched
# on or off while other wholes are chosen, as the parts of a country_stack_chart() do.
# The y axis is named after the column, in s$axis_name. Each country switched
# on has a colour of its own, as its line in a country_lines_chart() (see
# add_country_lines()): that of s$highlight (if any) is orange, and each of the others
# takes the first colour of chart_palette (without the orange) that no other country
# shown has, and keeps it while it's shown. The names of the parts are broken into as
# many lines as fit beside each other in a group, up to three, the rest cut short, as
# the names of the main groups of a waterfall chart (see add_country_waterfall()).
# The slider offers the years with a value for a part in the column for a country
# switched on (or, if none is, for any country), and when the choices change, it
# keeps its year, or moves to the nearest one offered, as in add_country_stacks()
# (which also tells how the year is shown, and kept for the title), starting from
# s$year. The tooltip shows the hovered group: the part and the year, then each
# country with a value, and its value followed by s$unit_suffix, with at most
# s$fraction_digits decimals (or two significant digits if that's more precise)
add_country_grouped_bars <- function(chart, s) {
  # As in add_country_lines()
  highlight_color <- "#ff994d"
  htmlwidgets::onRender(chart, "kiadas.countryGroupedBars",
    data = list(
      mainId = s$ids$main, columnId = if (length(s$columns) > 1) s$ids$var,
      yearId = s$ids$base, year = s$year, columns = as.list(s$columns),
      axisNames = as.list(setNames(s$axis_name, s$columns)),
      parts = lapply(s$parts, as.list),
      names = as.list(setNames(s$data$categories$name, s$data$categories$label)),
      countries = as.list(s$countries),
      # The position of each country among the countries of `data`
      positions = as.list(match(s$countries, s$data$countries) - 1L),
      valuesId = s$data$values_id, groupMembers = s$data$members,
      highlight = s$highlight,
      highlightColor = highlight_color,
      palette = as.list(setdiff(chart_palette, highlight_color)),
      unit = s$unit_suffix, digits = s$fraction_digits
    ))
}

# The Hungarian names `names` (of countries, or of groups of countries, as "EU27") in
# the ablative case, with "-tól" or "-től" ("from"), as the vowel harmony of their
# last word has it: "-tól" if its last vowel other than e, é, i and í (which go with
# either) is a back one (a, á, o, ó, u or ú), else "-től", also if it has no other
# vowels. A final "a" or "e" is lengthened ("Ausztria": "Ausztriától"). A name
# ending in a number takes the suffix of the number as it's said, after a hyphen
# ("EU27", said "EU huszonhét": "EU27-től"): of the last word of its name, that of its
# last digit other than 0, with its place. Stops for a name ending in an abbreviation
# without a number (as "EU"), as the rules here can't tell how it's said
ablative <- function(names) {
  vapply(names, \(name) {
    number <- regmatches(name, regexpr("[0-9]+$", name))
    if (length(number)) {
      n <- as.numeric(number)
      back <- if (n == 0) {
        TRUE                                     # nulla
      } else if (n %% 10 != 0) {
        n %% 10 %in% c(3, 6, 8)                  # három, hat, nyolc
      } else if (n %% 100 != 0) {
        n %/% 10 %% 10 %in% c(2, 3, 6, 8)        # húsz, harminc, hatvan, nyolcvan
      } else if (n %% 1000 != 0) {
        TRUE                                     # száz
      } else {
        n %% 1e6 == 0                            # ezer, but millió, milliárd
      }
      return(paste0(name, "-", if (back) "tól" else "től"))
    }
    word <- sub(".*[ -]", "", name)
    if (grepl("^[[:upper:]]{2,}$", word)) {
      stop("How the abbreviation ", name, " is said, and so its suffix, isn't known")
    }
    vowels <- regmatches(tolower(word), gregexpr("[aáeéiíoóöőuúüű]", tolower(word)))[[1]]
    harmonic <- vowels[!vowels %in% c("e", "é", "i", "í")]
    back <- length(harmonic) > 0 && harmonic[[length(harmonic)]] %in%
      c("a", "á", "o", "ó", "u", "ú")
    paste0(sub("e$", "é", sub("a$", "á", name)), if (back) "tól" else "től")
  }, "", USE.NAMES = FALSE)
}

# The definite article of the Hungarian names `names`: "az" before a vowel sound,
# else "a". A name starting with an abbreviation (two capitals, or a capital and a
# digit, as "EU27" or "V4") is taken to be said letter by letter, so what counts is
# the name of its first letter ("e" of E, but "vé" of V; "ef" of F, "es" of S, and so
# on). (So an abbreviation said as a word, as "NATO", would get the wrong article.)
# Other names are said as they're written. Stops for a name starting with a digit, as
# the rules here can't tell how it's said
definite_article <- function(names) {
  vapply(names, \(name) {
    if (grepl("^[0-9]", name)) {
      stop("How ", name, " is said, and so its article, isn't known")
    }
    first <- substr(name, 1, 1)
    vowel <- if (grepl("^[[:upper:]][[:upper:][:digit:]]", name)) {
      # The letters whose names start with a vowel
      grepl(first, "AÁEÉFIÍLMNOÓÖŐRSUÚÜŰXY", fixed = TRUE)
    } else {
      grepl(tolower(first), "aáeéiíoóöőuúüű", fixed = TRUE)
    }
    if (vowel) "az" else "a"
  }, "", USE.NAMES = FALSE)
}

# The forms of the Hungarian names of the countries `countries` (or of groups of
# countries: see group_names) that the title of a country_waterfall_chart() takes,
# each by the name: the name itself (`to`), and in the ablative case (`from`, see
# ablative()). The names of the groups come after their definite article (see
# definite_article()), as "az EU27-től", while those of the countries take none
country_title_forms <- function(countries) {
  grouped <- countries %in% group_names
  articled <- \(forms) {
    forms[grouped] <- paste(definite_article(countries[grouped]), forms[grouped])
    as.list(setNames(forms, countries))
  }
  list(to = articled(countries), from = articled(ablative(countries)))
}

# The filters and the waterfall chart of how the spending of two countries (or groups
# of countries: see group_names) differed in a year, main group by main group of
# COFOG, by Eurostat's accrual-based data (type "actual_cofog") in RawData, in the
# column `var` (see add_country_waterfall()): how much more of its GDP, or of its
# total spending, the country `to` (by its code) spent on each main group than the
# country chosen with the dropdown "Összehasonlítási alap" (at first `from`), which
# offers all the others. The reader can't change `to`, unless `choose_to` is TRUE,
# when it's chosen with a second dropdown ("Célország", at first `to`), and both
# dropdowns offer all the countries. The steps start from 0: each column, one
# for each main group, steps on from where the one before it ended, up (in blue) by
# as much as the second country spent more on the main group, or down (in red) by as
# much as it spent less. The steps come in decreasing order, from the largest step up
# to the largest step down (the equal ones in the order of the codes of their main
# groups). The last column ("Összesen", in grey) is where the steps end, the
# difference of the two countries' whole spending (the sums of their main groups),
# from 0. So relative to the total spending (in the column prop), the steps end at 0,
# while relative to the GDP (propgdp), they end at how much more of its GDP the
# second country spent in all.
# Radio buttons ("Megjelenítés módja") switch the chart between this waterfall
# ("Vízesés-diagram") and a bar chart ("Oszlopdiagram") of the same columns, in the
# same order and colours, but each from 0, without the connectors: a bar for each main
# group, up or down by the difference, and the last one that of the whole spending.
# At first it shows what `display` says: the bars ("bars") or the waterfall
# ("waterfall").
# With `axis_name` a list of the names of the axis for the ratios (`ratio`) and for
# the differences (`difference`), as for a country_contrast_chart(), further radio
# buttons labelled `contrast_label` switch between the differences ("Különbség") and
# the ratios ("Hányados"), at first at `contrast`: the second country's spending on
# each main group divided by the first one's, as bars from 1, where the two are on a
# par, up (in blue) where the second country spent more, or down (in red) where it
# spent less, in decreasing order, and the last one that of their whole spending. The
# axis of the ratios is logarithmic, of base 2, so that a ratio and its inverse are as
# far from 1, with round ratios as its ticks, three in each doubling where they fit
# (as 0.5, 0.67, 0.8, 1, 1.25, 1.5 and 2), else the powers of 2, ending at the ticks
# beyond the ratios shown (see kiadas.ratioTicks() in js/kiadas.js). The ratios of
# the main groups make no waterfall, as they don't add up to
# that of the whole (which is their average, weighted by the first country's shares of
# its whole spending), so they're only shown as bars, and while they're shown, the
# radio buttons of the display are hidden (see waterfall_filters()). As a log
# axis can't show a ratio that isn't positive, the slider then only offers the years in
# which both countries spent more than 0 on every main group.
# The y axis, of the differences (in difference_unit() of `unit`), always includes 0,
# which a darker line marks (that of the ratios, which have no unit, includes 1, which
# the line then marks). The year is chosen with a slider, among the years with data
# for both countries (at first the last one). If `var` has several columns, the chart
# plots the one chosen with radio buttons labelled `var_label`, which offer them by
# their names (the first one at first), and `axis_name` may give a different name for
# each (on the y axis, which shows the differences or the ratios; with the names of
# both, by measure). The tooltip shows the hovered
# column: the values of the two countries, followed by `unit` (unless it's ""), and
# their difference or ratio (see add_country_waterfall()). The dropdowns offer the countries
# with those of `first` (by their codes) first, in their order, and the others after
# them, in alphabetical order, as the legend of a country_lines_chart() lists them.
# The chart has no title if `title` is NULL, else `title` with "{to}" replaced by the
# name of the country `to` (or of the one chosen instead), and "{from}" by that of
# the one it's compared with, in the ablative case, the names of groups of countries
# after their article (see country_title_forms()), followed by the year. The page
# loads the values of the countries from a
# file of the columns `var` and `shared_columns` (see country_data()), by default
# those of the other charts of the countries, so that it shares theirs. As in
# category_chart(), each call has its own element ids (made from `id`), and the chart
# is only drawn once it comes near the viewport, then starting from the current
# choices of its controls. The helpers below, those that it shares with a
# year_waterfall_chart() (waterfall_axis_names() and the others after
# add_country_waterfall()), and those of country_chart() and of category_chart() make
# its parts
country_waterfall_chart <- function(var, axis_name, unit, title = NULL, var_label = NULL,
                                    from = "EU27", to = "HU", choose_to = FALSE,
                                    display = c("bars", "waterfall"),
                                    contrast = c("difference", "ratio"),
                                    contrast_label = "Összevetés módja:",
                                    first = c("HU", "EU27", "EU15", "EU11", "V4"),
                                    shared_columns = c("propgdp", "prop", "propParent"),
                                    id = paste0(var[[1]], "_country_waterfall")) {
  display <- match.arg(display)
  contrast <- match.arg(contrast)
  if (identical(from, to)) stop("`from` and `to` must be different countries")
  # The measures that the chart shows, and the names of the axis of each, by column
  axis_names <- waterfall_axis_names(var, axis_name, contrast)
  contrasted <- length(axis_names) > 1
  # The dropdowns of the two countries (or for a fixed second one, a hidden input of
  # its name: see country_waterfall_filters()) take the places of the main group and
  # the subgroup dropdowns of country_ids(), where add_chart_layout() looks for them.
  # The radio buttons of the display are this chart's own
  ids <- c(list(main = paste0(id, "_from"), sub = paste0(id, "_to")),
           country_ids(id, sub = FALSE, contrast = contrasted)[
             c("var", if (contrasted) "contrast", "base", "download", "chart")],
           list(display = paste0(id, "_display_choice")))
  columns <- unname(var)
  data <- country_data(union(columns, shared_columns))
  # As in country_chart()
  unit_suffix <- unit_suffix_for(unit)
  fraction_digits <- 1L
  # The names of the countries in the order of the dropdowns, and those of the two
  # chosen at first
  countries <- country_order(first, data$countries)$all
  pair <- unname(c(country_names, group_names)[c(from, to)])
  if (anyNA(pair) || !all(pair %in% data$countries)) {
    stop("No data for the countries ", toString(c(from, to)))
  }
  # The main groups, in the order of their codes
  parts <- data$categories[code == main]

  # At first the last of the years with data for both countries for every main group,
  # in the first column (positive ones, for the ratios), which the slider offers
  positions <- match(pair, data$countries)
  years <- Reduce(intersect, lapply(data$values[parts$label], \(category) {
    by_year <- category[[columns[[1]]]]
    names(by_year)[vapply(by_year, \(values) {
      !anyNA(values[positions]) && (contrast != "ratio" || all(values[positions] > 0))
    }, NA)]
  }))
  if (!length(years)) stop("No year with data for both ", toString(pair))
  year <- max(years)

  chart <- waterfall_frame(ids$chart, axis_names[[contrast]][[1]]) |>
    add_country_waterfall(ids, data, parts, columns, axis_names, contrast, year, unit,
                          fraction_digits) |>
    add_waterfall_description(unit_suffix, fraction_digits, contrasted, c(
      waterfall = paste("Vízesésdiagram: a célország főcsoportonkénti eltérései az",
                        "összehasonlítási alaptól, csökkenő sorrendben, nulláról induló",
                        "lépcsőkként, az utolsó oszlop az összes kiadásuk eltérése"),
      bars = paste("Oszlopdiagram: a célország főcsoportonkénti eltérései az",
                   "összehasonlítási alaptól, csökkenő sorrendben, az utolsó oszlop az",
                   "összes kiadásuk eltérése"),
      ratio = paste("Oszlopdiagram logaritmikus tengellyel: a célország főcsoportonkénti",
                    "kiadásai az összehasonlítási alap többszörösében, csökkenő",
                    "sorrendben, az utolsó oszlop az összes kiadásuk hányadosa")
    )) |>
    # The title names the two countries, and the year
    add_chart_layout(title, ids, year_label = "",
                     title_forms = country_title_forms(countries))

  # The files are also named after the measure and the display, as the images differ
  # by them
  country_block(
    country_waterfall_filters(ids, countries, pair, var, var_label, years, year, display,
                              choose_to, contrast, contrast_label),
    chart, ids, data, unit, var,
    choice_id = c(if (length(var) > 1) ids$var, ids$contrast, ids$display)
  )
}

# The controls of a country_waterfall_chart() (see there), with the ids `ids` (see
# there), in a row (see waterfall_filters(), which `var`, `var_label`, `display`,
# `contrast` and `contrast_label` go to): the dropdown of the first country, at first
# at pair[[1]], offering `countries` but the second one, pair[[2]], which is fixed: a
# hidden input of its name, which the chart and its title read as they would a
# dropdown. Or with `choose_to = TRUE`, the dropdowns of both countries, each offering
# all of `countries`, at first at the one of `pair`. Each dropdown is at least 12rem
# wide. Then the radio buttons of the chart, and the slider of the year, at first at
# `year` among `years` (see year_slider())
country_waterfall_filters <- function(ids, countries, pair, var, var_label, years, year,
                                      display, choose_to, contrast = "difference",
                                      contrast_label = NULL) {
  dropdown <- \(id, label, selected, offered) {
    filter_cell(
      wide = TRUE, width = "12rem",
      htmltools::tags$label(class = "form-label small mb-1", `for` = id, label),
      htmltools::tags$select(
        id = id, class = "form-select form-select-sm",
        lapply(offered, \(name) {
          htmltools::tags$option(value = name, selected = if (name == selected) NA, name)
        })
      )
    )
  }

  waterfall_filters(
    ids,
    htmltools::tagList(
      dropdown(ids$main, "Összehasonlítási alap:", pair[[1]],
               if (choose_to) countries else setdiff(countries, pair[[2]])),
      if (choose_to) {
        dropdown(ids$sub, "Célország:", pair[[2]], countries)
      } else {
        htmltools::tags$input(type = "hidden", id = ids$sub, value = pair[[2]])
      }
    ),
    year_slider(ids$base, years, year),
    var, var_label, display, contrast, contrast_label
  )
}

# The columns of a country_waterfall_chart() (see there), with the ids `ids` (see
# there), from `data` (see country_data()), of the two countries chosen with the
# dropdowns (the second one may be fixed instead: see country_waterfall_filters()),
# in the year chosen with the slider, in the column chosen with the radio
# buttons (or in the only one of `columns`): starting from 0, a step for each of the
# main groups `parts` (see country_data() for their `label` and `name`), by the second
# country's value less the first one's, in decreasing order of these differences
# (see country_waterfall_chart()), and the difference of their whole spending
# ("Összesen"), the sums of their main groups, from 0. Or, as the radio buttons of the
# display choose, the same columns as bars, each from 0, without the line that
# connects the steps (see country_waterfall_chart()); the chart tells its description
# for screen readers which of the two it shows (see kiadas.showView() in js/kiadas.js
# and add_chart_description()). With the names of the axis of the ratios too (in
# `axis_names`, which has those of each measure by its key, "ratio" and "difference"),
# the radio buttons ids$contrast choose between those columns and the ratios: the
# second country's value divided by the first one's, as bars from 1 on a log axis of
# base 2, in decreasing order, and the ratio of their whole spending (see
# country_waterfall_chart()), which the chart then also tells its other parts (see
# kiadas.waterfallColumns() in js/waterfall.js). The columns are labelled with the
# names of the main groups, broken into as many lines as fit beside each other in a
# column, up to three, the rest cut short (see kiadas.waterfall()), and the y axis is
# named after the column, in the names of the measure shown. The steps up (and the ratios
# above 1) are blue and those down red, as the comparisons in a heatmap (see
# diverging_colors), and the last column grey. The slider offers the years with a
# value for every main group for both countries in the column (a positive one, for the
# ratios; if there are none, the chosen year alone, when the chart is left empty), and
# when the choices change, it keeps its year, or moves to the nearest one offered, as
# in add_country_bars() (which also tells how the year is shown, and kept for the
# title), starting from `year`. The tooltip shows the hovered column, its name and the
# year: the values of the two countries (in the last column, their whole spending) in
# `unit`, the second one's (as Magyarország) first, with at most `fraction_digits`
# decimals (or two significant digits if that's more precise), and their difference,
# in difference_unit(), as the tooltip of a plan_actual_chart() gives the deviation
# from the plan, or their ratio, without a unit, with two decimals, as the ratios of a
# country_contrast_chart(). The data files have the same, in a row for each column,
# and so does the description for screen readers (see kiadas.showView() in
# js/kiadas.js). The hook's own `axisNames` are those of `contrast`, the measure shown
# at first, as in a contrast chart. kiadas.waterfall() (in js/waterfall.js) draws the
# columns, with the data of waterfall_hook_data()
add_country_waterfall <- function(chart, ids, data, parts, columns, axis_names, contrast,
                                  year, unit, fraction_digits) {
  htmlwidgets::onRender(chart, "kiadas.countryWaterfall",
    data = c(
      list(
        fromId = ids$main, toId = ids$sub, columnId = if (length(columns) > 1) ids$var,
        displayId = ids$display, yearId = ids$base, year = year,
        columns = as.list(columns),
        axisNames = as.list(setNames(axis_names[[contrast]], columns)),
        parts = as.list(parts$label), names = as.list(parts$name),
        countries = as.list(data$countries), valuesId = data$values_id,
        groupMembers = data$members
      ),
      waterfall_hook_data(ids, columns, axis_names, unit, fraction_digits)
    ))
}

# What the waterfall charts share (country_waterfall_chart(), which describes them,
# and year_waterfall_chart()): the helpers below

# The names of the y axis of a waterfall chart of the columns `var`, by the key of
# each measure that it shows, by column: with `axis_name` a list of the names for the
# ratios (`ratio`) and for the differences (`difference`), of both, else of the
# differences alone, which `axis_name` then names (in either case, by column, or one
# for all the columns). Stops unless `axis_name` is either, or if the chart is to show
# the ratios at first (with `contrast` "ratio") without names for them
waterfall_axis_names <- function(var, axis_name, contrast) {
  contrasted <- is.list(axis_name)
  if (contrasted && !setequal(names(axis_name), c("ratio", "difference"))) {
    stop("`axis_name` must be the names for the differences, or a list of the names ",
         "for the ratios (`ratio`) and for the differences (`difference`)")
  }
  if (!contrasted && contrast == "ratio") {
    stop("The chart can only show the ratios at first if `axis_name` names their axis")
  }
  measures <- if (contrasted) c("ratio", "difference") else "difference"
  lapply(setNames(measures, measures), \(k) {
    rep_len(if (contrasted) axis_name[[k]] else axis_name, length(var))
  })
}

# The chart of a waterfall chart, with the id `id`, and `axis_name` on its y axis, as
# its data hook finds it: the series that the hook fills in (see kiadas.waterfall() in
# js/waterfall.js), the connectors of the columns, a line through where each column
# ends, stepping at each column, under the columns, so that only its parts between
# them show (its colour is its own, as that of the diagonal of a plan_actual_chart());
# and the columns, each stacked on a transparent base whatever their signs, so that a
# step down goes down from the top of its base, and a step from below 0 starts there
# (as a ratio does from its base of 1, on the log axis). The labels of the x axis stay
# at the bottom of the plot, out of the way of the columns below 0, without its line
# and ticks, and the line of 0 (of 1, for the ratios) is drawn across the plot
# instead, in the colour of the line of the y axis. (Without the categories of the x
# axis, which the hook adds at once, as an empty list of them here would make
# echarts4r's e_x_axis() warn)
waterfall_frame <- function(id, axis_name) {
  chart <- e_chart(elementId = id)
  chart$x$opts$xAxis <- list(list(type = "category",
                                  axisLine = list(show = FALSE, onZero = FALSE),
                                  axisTick = list(show = FALSE)))
  chart$x$opts$series <- list(
    list(id = "connector", type = "line", step = "end", data = list(), symbol = "none",
         silent = TRUE, z = 1, color = "#888", lineStyle = list(width = 1)),
    list(id = "base", type = "bar", stack = "waterfall", data = list(), silent = TRUE,
         itemStyle = list(color = "transparent"), emphasis = list(disabled = TRUE)),
    list(id = "column", type = "bar", stack = "waterfall", stackStrategy = "all",
         data = list(),
         markLine = list(data = list(list(yAxis = 0)), symbol = "none", silent = TRUE,
                         animation = FALSE, label = list(show = FALSE),
                         emphasis = list(disabled = TRUE),
                         lineStyle = list(color = "#6e7079", type = "solid", width = 1)))
  )
  chart <- chart |>
    # Of series without names, which the title tells about
    e_legend(show = FALSE) |>
    # Formatted by the data hook, for the hovered column: kept within the chart, with
    # its lines wrapped, as the tooltip of the lines in add_category_lines()
    e_tooltip(trigger = "axis", axisPointer = list(type = "shadow"), confine = TRUE,
              extraCssText = "white-space: normal;") |>
    # A value axis, which the data hook makes logarithmic for the ratios
    e_y_axis(name = axis_name, axisLabel = list(formatter = axis_number_label)) |>
    add_chart_frame(x_name = "Kategória") |>
    # ECharts shrinks the plot so that the labels of the x axis (see below) end
    # within these bounds, which leave room for the credit below them, as in a
    # country_chart()
    e_grid(outerBounds = list(left = 0, right = 0, top = 0, bottom = 25))
  # Every column is labelled, vertically, as in a country_chart() (the data hook also
  # breaks the long names of the main groups into lines)
  chart$x$opts$xAxis[[1]]$axisLabel <- modifyList(chart$x$opts$xAxis[[1]]$axisLabel,
                                                  list(interval = 0, rotate = 90))
  chart
}

# The description of a waterfall chart for screen readers (see add_chart_description(),
# which `unit_suffix` and `fraction_digits` go to), which names the kind of chart it
# shows, as `types` says: the waterfall (`waterfall`), the bars of the differences
# (`bars`) and, with `contrasted = TRUE`, as it shows the ratios too, which it always
# shows as bars, theirs (`ratio`). The data hook describes the values itself
add_waterfall_description <- function(chart, unit_suffix, fraction_digits, contrasted,
                                      types) {
  add_chart_description(
    chart, types[["waterfall"]], unit_suffix, fraction_digits,
    # While it shows the bars (see kiadas.waterfall() in js/waterfall.js)
    modes = list(bars = list(type = types[["bars"]])),
    # While it shows the ratios
    contrasts = if (contrasted) {
      list(ratio = list(modes = list(bars = list(type = types[["ratio"]]))))
    }
  )
}

# The controls of a waterfall chart, with the ids `ids` (`var`, `contrast` and
# `display`, as country_waterfall_chart() names them), in a row (see filter_row()):
# first `choices`, those of what it compares (as the dropdowns of the countries); the
# radio buttons of the columns `var`, if there are several, labelled `var_label`; if
# the chart shows the ratios too (with ids$contrast), those of the measure, labelled
# `contrast_label`, in the order of the radio buttons of the method of the comparison
# of the other charts, at first at `contrast`; those of the display, at first at
# `display`; and then `sliders`, those of the years. The buttons of the display follow
# those of the measure, at once, as the page is read, as the chart only starts
# listening once it's drawn: while the ratios are chosen, which are only shown as bars,
# the buttons of the display are hidden (at first too, if `contrast` is "ratio"), with
# that of the bars checked, but the display chosen is kept, and checked again when the
# differences are chosen (see kiadas.waterfallFilters() in js/filters.js)
waterfall_filters <- function(ids, choices, sliders, var, var_label, display,
                              contrast = "difference", contrast_label = NULL) {
  filter_row(
    choices,
    if (length(var) > 1) {
      filter_cell(radio_buttons(id = ids$var, label = var_label, choices = var,
                                compact = TRUE))
    },
    if (!is.null(ids$contrast)) {
      filter_cell(radio_buttons(id = ids$contrast, label = contrast_label,
                                choices = c("Hányados" = "ratio", "Különbség" = "difference"),
                                selected = contrast, compact = TRUE))
    },
    filter_cell(hidden = if (contrast == "ratio") NA,
                radio_buttons(id = ids$display, label = "Megjelenítés módja:",
                              choices = c("Oszlopdiagram" = "bars",
                                          "Vízesés-diagram" = "waterfall"),
                              selected = display, compact = TRUE)),
    sliders,
    # After the controls, which it uses
    if (!is.null(ids$contrast)) {
      htmltools::tags$script(htmltools::HTML(sprintf(
        "kiadas.waterfallFilters({contrastId: %s, displayId: %s});",
        jsonlite::toJSON(ids$contrast, auto_unbox = TRUE),
        jsonlite::toJSON(ids$display, auto_unbox = TRUE)
      )))
    }
  )
}

# The data of the render hook of a waterfall chart that kiadas.waterfall() (in
# js/waterfall.js) reads, with the ids `ids` (see waterfall_filters()), of the columns
# `columns` in `unit`, with the names of the axis of each measure in `axis_names` (see
# waterfall_axis_names()): the units of the values, of their differences and of their
# ratios, in the headers of the data files (`units`) and after the numbers elsewhere
# (`suffixes`), with at most `fraction_digits` decimals, but two for the ratios
# (`digits`, see compared_values()); the colours of the columns (see
# add_country_waterfall()); and if the chart shows the ratios too, its radio buttons
# of the measure (`contrastId`), and the names of the axis of each measure, by its key
# and by column, as kiadas.viewData() (in js/kiadas.js) takes them (`contrasts`)
waterfall_hook_data <- function(ids, columns, axis_names, unit, fraction_digits) {
  c(
    list(
      units = list(value = unit, difference = difference_unit(unit), ratio = ""),
      suffixes = list(value = unit_suffix_for(unit),
                      difference = unit_suffix_for(difference_unit(unit)), ratio = ""),
      digits = list(value = fraction_digits, difference = fraction_digits,
                    ratio = compared_values(FALSE, unit)$digits),
      colors = list(total = "#999999",
                    up = diverging_colors$colors[[length(diverging_colors$colors)]],
                    down = diverging_colors$colors[[1]])
    ),
    if (!is.null(ids$contrast)) {
      list(contrastId = ids$contrast,
           contrasts = lapply(axis_names, \(names) {
             list(axisNames = as.list(setNames(names, columns)))
           }))
    }
  )
}

# The filters and the waterfall chart of how Hungary's spending differed between two
# years, main group by main group, in the column `var` of HURawData, as a
# country_waterfall_chart() compares two countries in a year (see there, which
# describes the columns, the radio buttons of the display and, with `axis_name` a list
# of the names for the ratios and for the differences, those of the measure, and
# `var_label`, `display`, `contrast` and `contrast_label`): how much more of the GDP,
# or of the total spending, went to each main group in the year chosen with the slider
# "Vizsgált év" (at first the last one with data) than in the year chosen with the
# slider "Összehasonlítási év" (at first the one before it). The main groups are those
# of the classification chosen with radio buttons ("Osztályozás", at first "Magyar"),
# in the type of data chosen with further radio buttons ("Adat", at first "Tervezet
# (pénzforgalmi)"), which only offer the types of data that come in it, as in a
# category_chart() showing parts (see native_classification). Both sliders offer the
# years with a value for every main group in the column (a positive one, for the
# ratios), and when the choices change, each keeps its year, or moves to the nearest
# one offered, but two different years are kept apart, in the same order (see
# kiadas.pairPositions() in js/kiadas.js), so that the two latest years stay the two
# latest when the type of data changes. The chart has no title if `title` is NULL, else
# `title` with "{from}" replaced by the year compared with, and "{to}" by the year
# examined, as the suffixes of year_title_forms() have them ("2026-ról 2027-re"),
# followed by the type of data chosen. As in category_chart(), each call has its own
# element ids (made from `id`), and the chart is only drawn once it comes near the
# viewport, then starting from the current choices of its controls. The helpers below,
# those that it shares with a country_waterfall_chart() (see there), and those of
# category_chart() make its parts
year_waterfall_chart <- function(var, axis_name, unit, title = NULL, var_label = NULL,
                                 display = c("bars", "waterfall"),
                                 contrast = c("difference", "ratio"),
                                 contrast_label = "Összevetés módja:",
                                 id = paste0(var[[1]], "_year_waterfall")) {
  display <- match.arg(display)
  contrast <- match.arg(contrast)
  # The measures that the chart shows, and the names of the axis of each, by column
  axis_names <- waterfall_axis_names(var, axis_name, contrast)
  contrasted <- length(axis_names) > 1
  # The sliders of the two years take the places of the main group and the subgroup
  # dropdowns of category_ids(), where add_chart_layout() looks for them: that of the
  # year compared with (`main`), and that of the year examined (`sub`). The radio
  # buttons of the measure and of the display are this chart's own
  ids <- c(category_ids(id)[c("classification", "type", "var")],
           list(contrast = if (contrasted) paste0(id, "_contrast_choice"),
                display = paste0(id, "_display_choice"),
                main = paste0(id, "_from_year"), sub = paste0(id, "_to_year")),
           category_ids(id)[c("download", "chart")])
  columns <- unname(var)
  values <- hu_values(columns)
  # As in category_chart()
  unit_suffix <- unit_suffix_for(unit)
  fraction_digits <- 1L
  # The classification and the type of data chosen at first, as in category_chart()
  start <- c(classification = "Magyar", type = "Tervezet (pénzforgalmi)")

  # The main groups of each classification, in its own types of data: a path for each
  # of their rows of HURawData, for the radio buttons of the classification and of the
  # type, and each main group once, in the order of their codes (as CategoryPaths has
  # them), with its code, label and name
  mains <- CategoryPaths[node == parent &
                           classification == native_classification[HURawData$type[key]]]
  paths <- mains[, .(classification, typeLabel = HURawData$typeLabel[key])]
  parts <- unique(mains[, .(classification, code = node, label = as.character(nameLabel),
                            name = HURawData$name[key])])

  # At first the last of the years with a value for every main group of the
  # classification and the type of data chosen at first, in the first column (a
  # positive one, for the ratios), examined, and compared with the year before it
  shown <- mains[classification == start[["classification"]] &
                   HURawData$typeLabel[key] == start[["type"]]]
  value <- HURawData[[columns[[1]]]][shown$key]
  counts <- table(HURawData$yearchr[shown$key][!is.na(value) &
                                                 (contrast != "ratio" | value > 0)])
  years <- sort(names(counts)[counts == uniqueN(shown$node)], method = "radix")
  if (!length(years)) stop("No year with data for every main group")
  pair <- c(years[max(1L, length(years) - 1L)], years[[length(years)]])

  chart <- waterfall_frame(ids$chart, axis_names[[contrast]][[1]]) |>
    add_year_waterfall(ids, values, parts, columns, axis_names, contrast, pair, unit,
                       fraction_digits) |>
    add_waterfall_description(unit_suffix, fraction_digits, contrasted, c(
      waterfall = paste("Vízesésdiagram: a vizsgált év főcsoportonkénti eltérései az",
                        "összehasonlítási évtől, csökkenő sorrendben, nulláról induló",
                        "lépcsőkként, az utolsó oszlop az összes kiadás eltérése"),
      bars = paste("Oszlopdiagram: a vizsgált év főcsoportonkénti eltérései az",
                   "összehasonlítási évtől, csökkenő sorrendben, az utolsó oszlop az",
                   "összes kiadás eltérése"),
      ratio = paste("Oszlopdiagram logaritmikus tengellyel: a vizsgált év",
                    "főcsoportonkénti kiadásai az összehasonlítási évi kiadások",
                    "többszörösében, csökkenő sorrendben, az utolsó oszlop az összes",
                    "kiadás hányadosa")
    )) |>
    # The title names the two years, and the type of data
    add_chart_layout(title, ids,
                     title_forms = year_title_forms(sort(unique(HURawData$yearchr),
                                                         method = "radix")),
                     end_id = ids$type)

  # The files are also named after the measure and the display, as the images differ
  # by them (the title names the years and the type of data)
  chart_block(
    htmltools::tagList(
      values$elements,
      year_waterfall_filters(ids, paths, var, var_label, years, pair, start, display,
                             contrast, contrast_label)
    ),
    chart, ids, unit, choice_id = c(if (length(var) > 1) ids$var, ids$contrast, ids$display),
    # As in the charts of the countries, the data files start with the name of the y
    # axis, which tells what the values are relative to, and the measure
    download_axis_name = TRUE
  )
}

# The forms of the years `years` (as text) that the title of a year_waterfall_chart()
# takes, each by the year: with "-ról" or "-ről" ("from") for the year compared with
# (`from`), and with "-ra" or "-re" ("to") for the year examined (`to`), as the vowel
# harmony of the number as it's said has it, which also decides between "-tól" and
# "-től" (see ablative()): "2026-ról 2027-re", "2024-ről 2025-re"
year_title_forms <- function(years) {
  back <- endsWith(ablative(years), "-tól")
  list(from = as.list(setNames(paste0(years, ifelse(back, "-ról", "-ről")), years)),
       to = as.list(setNames(paste0(years, ifelse(back, "-ra", "-re")), years)))
}

# The controls of a year_waterfall_chart() (see there), with the ids `ids` (see
# there), in a row (see waterfall_filters(), which `var`, `var_label`, `display`,
# `contrast` and `contrast_label` go to): the radio buttons of the classification and
# of the type of data, which only offer the types in the rows of `paths` of the chosen
# classification, at first at those of `start` (as the radio buttons of a
# category_chart() showing parts: see category_filters()); then the radio buttons of
# the chart, and the sliders of the year examined and of the year compared with, at
# first at the second and at the first year of `pair`, among `years` (see
# year_slider())
year_waterfall_filters <- function(ids, paths, var, var_label, years, pair, start,
                                   display, contrast = "difference",
                                   contrast_label = NULL) {
  waterfall_filters(
    ids,
    htmltools::tagList(
      filter_cell(radio_buttons(
        id = ids$classification, label = "Osztályozás:",
        choices = stringi::stri_sort(unique(paths$classification), locale = "hu"),
        selected = start[["classification"]], compact = TRUE
      )),
      filter_cell(filter_radio_dependent(
        id = ids$type, label = "Adat:", data = paths, group = ~typeLabel,
        parent_id = ids$classification, parent_group = ~classification,
        selected = start[["type"]], compact = TRUE
      ))
    ),
    htmltools::tagList(
      year_slider(ids$sub, years, pair[[2]], label = "Vizsgált év: "),
      year_slider(ids$main, years, pair[[1]], label = "Összehasonlítási év: ")
    ),
    var, var_label, display, contrast, contrast_label
  )
}

# The columns of a year_waterfall_chart() (see there), with the ids `ids` (see there),
# as those of a country_waterfall_chart() (see add_country_waterfall(), which
# describes them, and `axis_names`, `contrast`, `unit` and `fraction_digits`), but of
# the year examined contrasted with the year compared with, in the type of data chosen
# with its radio buttons, the values of hu_values() (`values`), of the main groups of
# the classification chosen with its radio buttons (by classification, the `label`s
# and the `name`s of `parts`), in the column chosen with the radio buttons (or in the
# only one of `columns`). The sliders of the two years offer the years with a value for
# every main group in the column (a positive one, for the ratios; if there are none,
# the chosen years alone, when the chart is left empty), at first those of `pair` (the
# year compared with first), and when the choices change, each keeps its year, or
# moves to the nearest one offered, but two different years are kept apart (see
# kiadas.pairPositions() in js/kiadas.js); each also shows its year, and keeps it for
# the title, as in add_country_bars(). The tooltip shows the hovered column, by its
# name: the values of the year examined and of the year compared with (in the last
# column, the whole spending), each named by its year, and their difference or ratio,
# and so do the data files and the description for screen readers
add_year_waterfall <- function(chart, ids, values, parts, columns, axis_names, contrast,
                               pair, unit, fraction_digits) {
  htmlwidgets::onRender(chart, "kiadas.yearWaterfall",
    data = c(
      list(
        classificationId = ids$classification, typeId = ids$type,
        fromId = ids$main, toId = ids$sub, years = as.list(pair),
        columnId = if (length(columns) > 1) ids$var, displayId = ids$display,
        columns = as.list(columns),
        axisNames = as.list(setNames(axis_names[[contrast]], columns)),
        parts = lapply(split(parts, by = "classification"), \(p) {
          list(labels = as.list(p$label), names = as.list(p$name))
        }),
        rowsId = values$rows, valuesIds = values$columns
      ),
      waterfall_hook_data(ids, columns, axis_names, unit, fraction_digits)
    ))
}
