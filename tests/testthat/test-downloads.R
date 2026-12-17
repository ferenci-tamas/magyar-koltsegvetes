# The downloadable files of the data, which index.qmd links to: the XLSX, the CSV
# (zipped) and the RDS, which must all have the same data, and be in the repository
# (GitHub serves them from there). The CSV file itself, which data_prepare.R zips,
# isn't in the repository (see .gitignore), so it's read from the ZIP file

testthat::local_edition(3)

# The ZIP file of the CSV file, and the name of the CSV file in it
zip_file <- function() project_file("koltsegvetes-funkcionalis-kiadas.zip")
csv_name <- "koltsegvetes-funkcionalis-kiadas.csv"

# `dt` as a CSV or an Excel file can give it back: with the factors as character
# strings, and the empty strings as missing values (which a CSV file can't tell apart)
comparable <- function(dt) {
  dt <- as.data.table(dt)
  for (col in names(dt)) {
    x <- dt[[col]]
    if (is.factor(x)) x <- as.character(x)
    if (is.character(x)) x[!is.na(x) & x == ""] <- NA
    set(dt, j = col, value = x)
  }
  dt
}

test_that("the CSV file in the ZIP file has the data of the RDS file", {
  dir <- withr::local_tempdir()
  csv <- fread(utils::unzip(zip_file(), files = csv_name, exdir = dir), sep = ";",
               dec = ",", encoding = "UTF-8", colClasses = list(character = "yearchr"))
  expect_named(csv, names(raw_data()))
  # fwrite() writes 15 significant digits
  expect_equal(comparable(csv), comparable(raw_data()), tolerance = 1e-13)
})

test_that("the ZIP file has the CSV file, and nothing else", {
  expect_identical(utils::unzip(zip_file(), list = TRUE)$Name, csv_name)
})

test_that("the Excel file has the data of the RDS file", {
  xlsx <- openxlsx::read.xlsx(project_file("koltsegvetes-funkcionalis-kiadas.xlsx"))
  expect_named(xlsx, names(raw_data()))
  expect_equal(comparable(xlsx), comparable(raw_data()), tolerance = 1e-13)
})

test_that("index.qmd links to the files of the data, which are in the repository", {
  links <- regmatches(page_text("index.qmd"), gregexpr(
    "\\[([A-Z]+)\\]\\(https://github\\.com/ferenci-tamas/magyar-koltsegvetes/raw/main/([^)]+)\\)",
    page_text("index.qmd")
  ))[[1]]
  files <- setNames(sub(".*/raw/main/([^)]+)\\)$", "\\1", links), sub("^\\[([A-Z]+)\\].*", "\\1", links))
  expect_setequal(names(files), c("XLSX", "CSV", "RDS"))
  expect_identical(files[["XLSX"]], "koltsegvetes-funkcionalis-kiadas.xlsx")
  expect_identical(files[["RDS"]], "koltsegvetes-funkcionalis-kiadas.rds")
  # The CSV file zipped, as the CSV file itself isn't in the repository
  expect_identical(files[["CSV"]], basename(zip_file()))
  expect_true(all(file.exists(project_file(files))))
  skip_if(!nzchar(Sys.which("git")), "git isn't found")
  tracked <- vapply(files, \(f) {
    processx::run("git", c("ls-files", "--error-unmatch", f), wd = project_root,
                  error_on_status = FALSE)$status == 0
  }, NA)
  expect_true(all(tracked), label = paste("in git:", toString(files[!tracked])))
})
