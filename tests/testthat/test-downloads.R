# The downloadable files of the data, which index.qmd links to: the XLSX, the CSV
# (zipped) and the RDS, which must all have the same data, and be in the repository
# (GitHub serves them from there)

testthat::local_edition(3)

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

test_that("the CSV file has the data of the RDS file", {
  csv <- fread(project_file("koltsegvetes-funkcionalis-kiadas.csv"), sep = ";", dec = ",",
               encoding = "UTF-8", colClasses = list(character = "yearchr"))
  expect_named(csv, names(raw_data()))
  # fwrite() writes 15 significant digits
  expect_equal(comparable(csv), comparable(raw_data()), tolerance = 1e-13)
})

test_that("the ZIP file has the CSV file, and nothing else", {
  zip <- project_file("koltsegvetes-funkcionalis-kiadas.zip")
  csv <- project_file("koltsegvetes-funkcionalis-kiadas.csv")
  listing <- utils::unzip(zip, list = TRUE)
  expect_identical(listing$Name, basename(csv))
  con <- unz(zip, listing$Name, open = "rb")
  zipped <- readBin(con, "raw", n = listing$Length + 1)
  close(con)
  expect_identical(length(zipped), as.integer(file.size(csv)))
  expect_identical(digest::digest(zipped, "md5", serialize = FALSE), unname(tools::md5sum(csv)))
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
  # The CSV file, as it is or zipped
  expect_true(files[["CSV"]] %in% c("koltsegvetes-funkcionalis-kiadas.csv",
                                     "koltsegvetes-funkcionalis-kiadas.zip"))
  expect_true(all(file.exists(project_file(files))))
  skip_if(!nzchar(Sys.which("git")), "git isn't found")
  tracked <- vapply(files, \(f) {
    processx::run("git", c("ls-files", "--error-unmatch", f), wd = project_root,
                  error_on_status = FALSE)$status == 0
  }, NA)
  expect_true(all(tracked), label = paste("in git:", toString(files[!tracked])))
})
