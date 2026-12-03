# The rendered site in docs/ (which GitHub Pages publishes): that it's rendered from
# the current code and data, so that the published site isn't stale. These fail
# after the data or the charts change, until the site is rendered again (quarto
# render); and are skipped while it hasn't been rendered at all

testthat::local_edition(3)

test_that("the charts of docs/kiadas.html are those of the current code and data", {
  html <- docs_html("kiadas.html")
  skip_if(is.null(html), "docs/kiadas.html hasn't been rendered")
  rendered <- widgets(html)
  current <- unlist(lapply(page()$charts, `[[`, "widgets"), recursive = FALSE)
  expect_setequal(names(rendered), names(current))
  for (id in intersect(names(current), names(rendered))) {
    expect_identical(rendered[[id]], current[[id]], label = paste("the data of", id))
  }
})

test_that("the data that the charts of docs/kiadas.html share are the current ones", {
  html <- docs_html("kiadas.html")
  skip_if(is.null(html), "docs/kiadas.html hasn't been rendered")
  # Their ids are made from their contents (see shared_json() in charts.R)
  ids <- \(h) {
    re <- '<script type="application/json" id="(kiadas_data_[^"]*)">'
    sub(re, "\\1", regmatches(h, gregexpr(re, h, perl = TRUE))[[1]], perl = TRUE)
  }
  current <- paste(vapply(page()$charts, `[[`, "", "html"), collapse = "\n")
  expect_setequal(ids(html), ids(current))
})

test_that("the countries' values in docs/ are the current ones", {
  skip_if(is.null(docs_html("kiadas.html")), "docs/kiadas.html hasn't been rendered")
  dependencies <- unlist(lapply(page()$charts, `[[`, "dependencies"), recursive = FALSE)
  dependencies <- Filter(\(d) startsWith(d$name, "country_values_"), dependencies)
  expect_gt(length(dependencies), 0)
  # As the page keeps them: of those of the same name, the latest version (see
  # htmltools::resolveDependencies()), with its file as the charts made it
  files <- unlist(lapply(page()$charts, `[[`, "files"))
  for (d in htmltools::resolveDependencies(dependencies)) {
    folder <- paste0(d$name, "-", d$version)
    rendered <- project_file("docs", "site_libs", folder, "values.js")
    expect_true(file.exists(rendered), label = paste(folder, "in docs/site_libs"))
    if (file.exists(rendered)) {
      expect_identical(unname(tools::md5sum(rendered)), unname(files[[paste0(folder, "/values.js")]]))
    }
  }
})

test_that("the values that fuggelek.html computes in its text are the current ones", {
  html <- docs_html("fuggelek.html")
  skip_if(is.null(html), "docs/fuggelek.html hasn't been rendered")
  text <- squish(xml2::xml_text(xml2::read_html(html)))
  lines <- readLines(project_file("fuggelek.qmd"), encoding = "UTF-8", warn = FALSE)
  starts <- grep("^```\\{r", lines)
  ends <- grep("^```\\s*$", lines)
  chunk <- \(s) lines[(s + 1):(min(ends[ends > s]) - 1)]
  env <- new.env(parent = globalenv())
  withr::with_dir(project_root, {
    setup <- gsub("knitr::knit_global()", "environment()", chunk(starts[1]), fixed = TRUE)
    eval(parse(text = setup, encoding = "UTF-8"), envir = env)
    # Each value in its sentence: with the plain words around it in the source, as the
    # rendered page has them
    prose <- paste(lines[-unlist(lapply(starts, \(s) s:min(ends[ends > s])))], collapse = " ")
    inline <- gregexpr("`r ([^`]+)`", prose, perl = TRUE)
    codes <- regmatches(prose, inline)[[1]]
    expect_gt(length(codes), 0)
    for (k in seq_along(codes)) {
      at <- inline[[1]][k]
      before <- regmatches(substr(prose, 1, at - 1),
                           regexpr("[\\p{L}\\p{N} ,]{0,25}$", substr(prose, 1, at - 1), perl = TRUE))
      after_text <- substr(prose, at + attr(inline[[1]], "match.length")[k], nchar(prose))
      after <- regmatches(after_text, regexpr("^[\\p{L}\\p{N} ,]{0,25}", after_text, perl = TRUE))
      value <- eval(parse(text = sub("^`r (.*)`$", "\\1", codes[k]), encoding = "UTF-8"), envir = env)
      expected <- squish(paste0(before, value, after))
      expect_true(grepl(expected, text, fixed = TRUE), label = paste0("\"", expected, "\" in fuggelek.html"))
    }
    # And the lists of the groups' members, by the chunk that writes them
    asis <- Filter(\(s) any(grepl("results: asis", chunk(s))), starts)
    for (s in asis) {
      written <- utils::capture.output(eval(parse(text = chunk(s), encoding = "UTF-8"), envir = env))
      items <- squish(sub("^- ", "", written[nzchar(written)]))
      expect_true(all(vapply(items, grepl, NA, x = text, fixed = TRUE)),
                  label = "the lists of the groups' members in fuggelek.html")
    }
  })
})
