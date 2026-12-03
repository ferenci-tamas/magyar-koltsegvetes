# data_prepare.R run again, on the snapshots it saved of its sources: it must make
# exactly the saved data, so that these are up to date with the code, and nobody has
# changed them by hand

testthat::local_edition(3)

# The snapshot that stands for each download of data_prepare.R: of Eurostat's tables
# by their ids, and of the database of the budgets (the other project) by its URL
eurostat_snapshots <- c(gov_10a_exp = "ESData.rds", prc_hicp_aind = "InflData.rds",
                        nama_10_gdp = "NAMA10Data.rds")
budget_url <- "magyar-koltsegvetes-funkcionalis-kiadasok\\.rds$"

# The files of the project (not in its folders), with their MD5 sums
project_files_md5 <- function() {
  files <- list.files(project_root, full.names = TRUE)
  files <- files[!dir.exists(files)]
  tools::md5sum(files)
}

# Runs data_prepare.R in a temporary copy of its inputs (the R and CSV files and the
# snapshots of the project, not its outputs), without the internet: its downloads
# read the snapshots (see above), and its outputs aren't written. (The copy keeps the
# project's files safe even if something were.) A list of the environment it ran in
# (`env`), the files it left in the copy besides its inputs (`written`), how many
# downloads and outputs of each kind its code has (`calls`), and whether the files of
# the project were the same after the run (`untouched`)
run_data_prepare <- function() cached("data_prepare_run", {
  before <- project_files_md5()
  work <- tempfile("data-prepare-")
  dir.create(work)
  on.exit(unlink(work, recursive = TRUE))
  inputs <- list.files(project_root, pattern = "\\.(R|csv|rds)$")
  inputs <- inputs[!startsWith(inputs, "koltsegvetes-funkcionalis-kiadas")]
  file.copy(project_file(inputs), work)
  code <- paste(readLines(file.path(work, "data_prepare.R"), encoding = "UTF-8", warn = FALSE),
                collapse = "\n")
  count <- \(text) lengths(regmatches(code, gregexpr(text, code, fixed = TRUE)))
  calls <- c(get_eurostat = count("eurostat::get_eurostat("), url = count("url("),
             write.xlsx = count("openxlsx::write.xlsx("), saveRDS = count("saveRDS("),
             fwrite = count("fwrite("), zip = count("zip("))
  code <- gsub("eurostat::get_eurostat(", ".snapshot_of(", code, fixed = TRUE)
  code <- gsub("openxlsx::write.xlsx(", ".no_output(", code, fixed = TRUE)
  env <- new.env(parent = globalenv())
  env$.snapshot_of <- function(id, ...) {
    if (!id %in% names(eurostat_snapshots)) {
      stop("data_prepare.R downloads ", id, ", which the test has no snapshot of")
    }
    readRDS(eurostat_snapshots[[id]])
  }
  env$url <- function(description, ...) {
    if (!grepl(budget_url, description)) {
      stop("data_prepare.R downloads ", description, ", which the test has no snapshot of")
    }
    "HunData.rds"
  }
  env$.no_output <- env$saveRDS <- env$fwrite <- env$zip <- function(...) invisible(NULL)
  env$source <- function(file, ...) base::source(file, local = env, encoding = "UTF-8")
  withr::with_dir(work, eval(parse(text = code, encoding = "UTF-8"), envir = env))
  list(env = env, written = setdiff(list.files(work), inputs), calls = calls,
       untouched = identical(before, project_files_md5()))
})

# `dt` without the indices that data.table adds as it's subset, as these aren't data
plain <- function(dt) {
  dt <- copy(dt)
  setindex(dt, NULL)
  dt
}

test_that("data_prepare.R downloads only what the test has snapshots of", {
  calls <- run_data_prepare()$calls
  # If these change, run_data_prepare() needs to stand in for the new downloads and
  # outputs too
  expect_identical(calls[["get_eurostat"]], length(eurostat_snapshots))
  expect_identical(calls[["url"]], 1L)
  expect_identical(calls[["write.xlsx"]], 1L)
})

test_that("running data_prepare.R here writes nothing, and leaves the project alone", {
  run <- run_data_prepare()
  expect_length(run$written, 0)
  expect_true(run$untouched)
})

test_that("data_prepare.R makes exactly the saved data from its snapshots", {
  prepared <- run_data_prepare()$env$RawData
  expect_s3_class(prepared, "data.table")
  expect_equal(plain(prepared), plain(raw_data()), tolerance = 0)
})

test_that("the snapshots are of what data_prepare.R asks Eurostat for", {
  es <- snapshot("ESData")
  expect_identical(unique(es$freq), "A")
  expect_identical(unique(es$unit), "MIO_NAC")
  expect_identical(unique(es$sector), "S13")
  expect_identical(unique(es$na_item), "TE")
  expect_setequal(unique(es$geo), member_states())
  infl <- snapshot("InflData")
  expect_identical(unique(infl$unit), "INX_A_AVG")
  expect_identical(unique(infl$coicop), "CP00")
  expect_setequal(unique(infl$geo), member_states())
  nama <- snapshot("NAMA10Data")
  expect_setequal(unique(nama$na_item), c("B1GQ", "P3_S13"))
  expect_true(all(c("CP_MNAC", "CP_MEUR", "PD15_NAC") %in% nama$unit))
  expect_setequal(unique(nama$geo), member_states())
})
