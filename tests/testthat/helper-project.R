# Helpers of the tests in tests/testthat (see tests/README.md), which testthat
# sources before the tests: where the project is, its inputs and outputs (each read
# only once, and kept for all the tests), what the rules documented in fuggelek.qmd
# say the data must be, and the page kiadas.qmd as knitting makes it

library(data.table)

# The folder of the project: the nearest one up from the working directory (testthat
# runs the tests in tests/testthat) with _quarto.yml and data_prepare.R
project_root <- local({
  dir <- normalizePath(getwd(), winslash = "/")
  while (!all(file.exists(file.path(dir, c("_quarto.yml", "data_prepare.R"))))) {
    if (dirname(dir) == dir) stop("The folder of the project isn't above ", getwd())
    dir <- dirname(dir)
  }
  dir
})

# The path of the file `...` of the project
project_file <- function(...) file.path(project_root, ...)

# What the tests have read or computed, by name (see cached())
test_cache <- new.env(parent = emptyenv())

# The value of `expr`, which is only evaluated the first time it's asked for under
# `name`, and kept for the other tests
cached <- function(name, expr) {
  if (!exists(name, envir = test_cache, inherits = FALSE)) {
    assign(name, expr, envir = test_cache)
  }
  get(name, envir = test_cache, inherits = FALSE)
}

# aggregates.R and countries.R, sourced into an environment of their own, as the page
# and data_prepare.R source them: the aggregates of one classification made of the
# codes of the other (`aggregates`, with its helpers), and the countries and their
# groups (`CountryTable`, `country_groups`)
project_code <- function() cached("project_code", {
  env <- new.env(parent = globalenv())
  withr::with_dir(project_root, {
    source("aggregates.R", local = env, encoding = "UTF-8")
    source("countries.R", local = env, encoding = "UTF-8")
  })
  env
})

# The codes of the members of each group of countries, by the group's code
country_groups <- function() project_code()$country_groups

# The codes of the groups of countries, and of the member states
group_codes <- function() names(country_groups())
member_states <- function() country_groups()$EU27

# The data of the page, as data_prepare.R saved them
raw_data <- function() {
  cached("raw_data", readRDS(project_file("koltsegvetes-funkcionalis-kiadas.rds")))
}

# Their rows of the countries themselves (not of the groups of countries)
country_rows <- function() cached("country_rows", raw_data()[!geo %in% group_codes()])

# The snapshot of a source, as data_prepare.R saved it before processing it: HunData
# (the budgets, from the other project), ESData (Eurostat's gov_10a_exp), InflData
# (prc_hicp_aind) or NAMA10Data (nama_10_gdp)
snapshot <- function(name) cached(paste0("snapshot_", name), {
  as.data.table(readRDS(project_file(paste0(name, ".rds"))))
})

# The CSV input `file` of the project, as data_prepare.R reads it
project_csv <- function(file) {
  cached(paste0("csv_", file), fread(project_file(file), encoding = "UTF-8"))
}

# How far the sum of `n` published figures, each rounded to `unit`, may be from the
# published figure of their total, rounded the same way: half a unit for each
rounding_tolerance <- function(n, unit) 0.5 * unit * (n + 1)

# `x` with each run of whitespace (as the line breaks of the names of axes) a space
squish <- function(x) gsub("\\s+", " ", trimws(x))

# The documents of the source that the cash-based data take each year's plan and
# actual spending from, by the rule of fuggelek.qmd: the year's closing accounts
# (zárszámadás); for the plans of the years after the last closing accounts, their
# budget bills (tervezet); and for the actual spending of a year without closing
# accounts of its own (2002), the next year's, which give the previous year's
# actual spending too. A row for each year and type (`year`, `type`), with its
# document (`doc_type`, `doc_year`)
hungarian_sources <- function() cached("hungarian_sources", {
  hun <- snapshot("HunData")
  closing <- sort(unique(hun[doc_type == "Zarszamadas", doc_year]))
  bills <- sort(unique(hun[doc_type == "Tervezet", doc_year]))
  later <- bills[bills > max(closing)]
  gaps <- setdiff(seq(min(closing), max(closing)), closing)
  gaps <- gaps[(gaps + 1) %in% closing]
  rbind(
    data.table(year = closing, type = "original_plan", doc_type = "Zarszamadas",
               doc_year = closing),
    data.table(year = later, type = "original_plan", doc_type = "Tervezet", doc_year = later),
    data.table(year = closing, type = "actual", doc_type = "Zarszamadas", doc_year = closing),
    data.table(year = gaps, type = "actual", doc_type = "Zarszamadas", doc_year = gaps + 1)
  )[, `:=`(year = as.integer(year), doc_year = as.integer(doc_year))]
})

# The values that this rule takes from the source (see hungarian_sources()): for each
# year and type, a row for each main group and subgroup of the classification, with
# its `level`, and its value in the year's document (`source_value`, NA where the
# document has no value, or no row)
hungarian_expected <- function() cached("hungarian_expected", {
  hun <- copy(snapshot("HunData"))[level %in% c("main_group", "subgroup")]
  hun[, `:=`(year = as.integer(year), doc_year = as.integer(doc_year))]
  codes <- unique(hun[, .(huncode, level)])
  grid <- hungarian_sources()[, .(huncode = codes$huncode, level = codes$level),
                              by = .(year, type, doc_type, doc_year)]
  hun[, .(doc_type, doc_year, year, type, huncode, source_value = value)][
    grid, on = .(doc_type, doc_year, year, type, huncode)]
})

# Eurostat's accrual-based data as data_prepare.R takes them from the snapshot of
# gov_10a_exp: of the general government (S13), total expenditure (TE), in million
# national currency (MIO_NAC), of the member states, in the years with Hungarian
# data, with Eurostat's own total (COFOG code TOTAL)
eurostat_raw <- function() cached("eurostat_raw", {
  es <- snapshot("ESData")[freq == "A" & unit == "MIO_NAC" & sector == "S13" &
                             na_item == "TE" & geo %in% member_states()]
  es <- es[, .(geo, year = as.integer(year(time)), cofog = cofog99, value = values)]
  es[year %in% es[geo == "HU" & !is.na(value), unique(year)]]
})

# The year whose prices the real values are in: the one in which all the deflators of
# Hungary are 1
deflator_base_year <- function() cached("deflator_base_year", {
  hu <- unique(raw_data()[geo == "HU", .(year, deflatorGDP, deflatorHICP, deflatorP3S13)])
  hu[abs(deflatorGDP - 1) < 1e-12 & abs(deflatorHICP - 1) < 1e-12 &
       abs(deflatorP3S13 - 1) < 1e-12, year]
})

# Every element named `key` in the nested list `x`, with the path to it (the names,
# or positions, of the lists it's in, joined by "/"): a list of `path` and `value`
find_key <- function(x, key, path = character()) {
  if (!is.list(x)) return(list())
  keys <- if (is.null(names(x))) as.character(seq_along(x)) else names(x)
  found <- if (key %in% names(x)) {
    list(list(path = paste(path, collapse = "/"), value = x[[key]]))
  }
  c(found, unlist(lapply(seq_along(x), \(k) find_key(x[[k]], key, c(path, keys[k]))),
                  recursive = FALSE))
}

# The widgets in the HTML `html`, by the id of their element: the data of each as
# htmlwidgets embeds them in the page (with `x`, the chart's options, and `jsHooks`,
# its render hooks with their data)
widgets <- function(html) {
  re <- '<script type="application/json" data-for="([^"]*)">(.*?)</script>'
  found <- regmatches(html, gregexpr(re, html, perl = TRUE))[[1]]
  setNames(lapply(sub(re, "\\2", found, perl = TRUE), jsonlite::fromJSON,
                  simplifyVector = FALSE),
           sub(re, "\\1", found, perl = TRUE))
}

# The data of the render hooks of the widget `widget` (see widgets()) whose code is
# `code` (as "kiadas.columnChoice"), or of all of them, with their codes
hook_data <- function(widget, code = NULL) {
  hooks <- widget$jsHooks$render
  if (!is.null(code)) hooks <- Filter(\(h) identical(h$code, code), hooks)
  lapply(hooks, \(h) c(list(code = h$code), h$data))
}

# The page kiadas.qmd as knitting makes it, in the collation `collation` (as
# Sys.setlocale() takes it, "" for the system's, as when rendering; testthat sorts
# in C's): its first chunk (the setup) evaluated in an environment of its own (`env`,
# in place of knitr::knit_global()), then the other chunks in order, with
# knitr.in.progress set, as the page embeds the data that several charts share only
# once while knitting (see json_element() in charts.R). A list of `env` and `charts`,
# with one for each of the other chunks: its first line (`line`), the function it
# calls (`fun`), the arguments of the call, evaluated, and `var` by the function's
# default if the call doesn't give it (`args`), its HTML (`html`), the data of its
# widgets (`widgets`, see widgets()), its HTML dependencies (`dependencies`), and the
# MD5 sums of their files of data, by "name-version/file" (`files`), as they were
# right after the chunk, since the charts of the countries all write theirs into the
# same folder (see country_values_dependency() in charts.R)
evaluate_page <- function(collation) {
  lines <- readLines(project_file("kiadas.qmd"), encoding = "UTF-8", warn = FALSE)
  starts <- grep("^```\\{r", lines)
  ends <- grep("^```\\s*$", lines)
  chunks <- lapply(starts, \(s) {
    list(line = s, code = lines[(s + 1):(min(ends[ends > s]) - 1)])
  })
  env <- new.env(parent = globalenv())
  withr::local_collate(collation)
  charts <- withr::with_dir(project_root, {
    setup <- gsub("knitr::knit_global()", "environment()", chunks[[1]]$code, fixed = TRUE)
    eval(parse(text = setup, keep.source = FALSE, encoding = "UTF-8"), envir = env)
    withr::with_options(list(knitr.in.progress = TRUE), lapply(chunks[-1], \(chunk) {
      exprs <- parse(text = chunk$code, keep.source = FALSE, encoding = "UTF-8")
      for (e in exprs) result <- eval(e, envir = env)
      call <- exprs[[length(exprs)]]
      fun <- get(as.character(call[[1]]), envir = env)
      args <- lapply(as.list(match.call(fun, call))[-1], eval, envir = env)
      if (is.null(args$var)) args$var <- eval(formals(fun)$var)
      rendered <- htmltools::renderTags(result)
      files <- unlist(lapply(rendered$dependencies, \(d) {
        if (length(d$attachment)) {
          setNames(unname(tools::md5sum(file.path(d$src$file, d$attachment))),
                   paste0(d$name, "-", d$version, "/", d$attachment))
        }
      }))
      list(line = chunk$line, fun = as.character(call[[1]]), args = args,
           html = as.character(rendered$html), widgets = widgets(rendered$html),
           dependencies = rendered$dependencies, files = files)
    }))
  })
  list(env = env, charts = charts)
}

# The page as rendering makes it, in the system's collation (see evaluate_page())
page <- function() cached("page", evaluate_page(""))

# The collations of `candidates` (as Sys.setlocale() takes them) that sort differently
# from the system's own, in which page() is evaluated, and from each other: C, and
# Hungarian under its names on Windows and on Unix, in which the page's ids and keys
# would sort differently if the charts sorted them in the session's collation. Of
# those that sort alike, only the first, as the others would only make the same page
# again (as hu_HU.UTF-8 and hu_HU.utf8, which on Windows are Hungarian_Hungary.utf8);
# and none that the system can't set, which leaves its own
other_collations <- function(candidates = c("C", "Hungarian_Hungary.utf8", "hu_HU.UTF-8",
                                            "hu_HU.utf8")) {
  # How a collation sorts: the order of words that C and Hungarian sort differently,
  # by case, accents and digraphs (as cs, a letter of its own in Hungarian)
  probe <- c("cs", "cz", "c", "d", "a", "Á", "b", "e", "é", "o", "ö", "ő", "Ország",
             "Összesen", "p", "z", "Z", "1", "_")
  sorted <- \(collation) tryCatch(
    suppressWarnings(withr::with_collate(collation, paste(sort(probe), collapse = " "))),
    error = \(e) NA_character_
  )
  orders <- vapply(candidates, sorted, "")
  candidates[!is.na(orders) & orders != sorted("") & !duplicated(orders)]
}

# All the HTML of the charts of the page, parsed (see page())
page_document <- function() cached("page_document", {
  xml2::read_html(paste(vapply(page()$charts, `[[`, "", "html"), collapse = "\n"))
})

# The radio buttons in the fieldset `fieldset` (an xml2 node): a row for each, with the
# id of its group (`group`), its `value` and its label (`label`), and whether it's
# checked (`checked`). NULL if it has none
fieldset_radios <- function(fieldset) {
  inputs <- xml2::xml_find_all(fieldset, ".//input[@type='radio']")
  if (!length(inputs)) return(NULL)
  ids <- xml2::xml_attr(inputs, "id")
  data.table(
    group = xml2::xml_attr(fieldset, "id"), value = xml2::xml_attr(inputs, "value"),
    label = vapply(ids, \(id) {
      xml2::xml_text(xml2::xml_find_first(fieldset, sprintf(".//label[@for='%s']", id)))
    }, ""),
    checked = !is.na(xml2::xml_attr(inputs, "checked"))
  )
}

# The radio buttons of the page (see page_document()), as fieldset_radios() gives them,
# with the choice of their parents that they're shown for (`parents`): NA for those in
# the page's HTML, which are checked or not as at first. The HTML only has the buttons
# of filter_radio_dependent() (see charts.R) for the first choice of their parents:
# those for each choice are in the JSON of its script, by the choice (as
# kiadas.parentKey() in js/filters.js joins the parents' values)
page_radios <- function() cached("page_radios", {
  doc <- page_document()
  shown <- rbindlist(lapply(xml2::xml_find_all(doc, "//fieldset"), fieldset_radios))
  # The contents last up to the last ", selected: ", which comes after them
  re <- paste0('(?s)^kiadas\\.filterRadioDependent\\(\\{contents: (\\{.*\\}), ',
               'selected: .*, id: ("[^"]*"), parents: .*\\}\\);$')
  scripts <- trimws(xml2::xml_text(xml2::xml_find_all(doc, "//script")))
  scripts <- scripts[grepl("kiadas.filterRadioDependent(", scripts, fixed = TRUE)]
  if (!all(grepl(re, scripts, perl = TRUE))) {
    stop("The script of filter_radio_dependent() has changed: update page_radios() to ",
         "read the radio buttons that it shows")
  }
  dependent <- rbindlist(lapply(scripts, \(script) {
    id <- jsonlite::fromJSON(sub(re, "\\2", script, perl = TRUE))
    contents <- jsonlite::fromJSON(sub(re, "\\1", script, perl = TRUE), simplifyVector = FALSE)
    rbindlist(lapply(names(contents), \(key) {
      html <- sprintf('<fieldset id="%s">%s</fieldset>', id, contents[[key]])
      radios <- fieldset_radios(xml2::xml_find_first(xml2::read_html(html), "//fieldset"))
      if (length(radios)) radios[, parents := key]
      radios
    }))
  }))
  rbind(shown[, parents := NA_character_], dependent)
})

# The rendered page docs/`file`, as text (NULL if it hasn't been rendered)
docs_html <- function(file) cached(paste0("docs_", file), {
  path <- project_file("docs", file)
  if (file.exists(path)) {
    paste(readLines(path, encoding = "UTF-8", warn = FALSE), collapse = "\n")
  }
})

# The prose of the page `file` (a .qmd of the project), its lines outside its chunks
# of code joined by spaces, so that a sentence can be found even if it's broken into
# lines
page_text <- function(file) cached(paste0("text_", file), {
  lines <- readLines(project_file(file), encoding = "UTF-8", warn = FALSE)
  in_chunk <- cumsum(grepl("^```", lines)) %% 2 == 1 | grepl("^```", lines)
  squish(paste(lines[!in_chunk], collapse = " "))
})

# The parts of the sentence of `text` that the regular expression `pattern` matches,
# as its groups (as regmatches() gives them, without the whole match). Fails, naming
# `what`, if there's no such sentence: the test then needs updating to the new
# wording
sentence <- function(text, pattern, what) {
  m <- regmatches(text, regexec(pattern, text, perl = TRUE))[[1]]
  if (!length(m)) {
    stop("The sentence ", what, " isn't found: if it has been reworded, update the ",
         "pattern of the test to the new wording")
  }
  m[-1]
}

# Skips a test that needs Eurostat's API, offline, or with the environment variable
# KIADAS_TESTS_OFFLINE set to "true". (Not by testthat::skip_if_offline(), which also
# skips unless NOT_CRAN is set)
skip_without_eurostat <- function() {
  testthat::skip_if(identical(Sys.getenv("KIADAS_TESTS_OFFLINE"), "true"),
                    "KIADAS_TESTS_OFFLINE is set")
  testthat::skip_if_not_installed("curl")
  testthat::skip_if(is.null(curl::nslookup("ec.europa.eu", error = FALSE)),
                    "Eurostat isn't reachable")
}
