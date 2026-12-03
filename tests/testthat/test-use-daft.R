test_that("use_daft creates the default structure and returns invisibly", {
  local_project()

  text <- console_text(result <- withVisible(use_daft()))

  expected <- c("README.md",
                "01_data", "02_analysis", "03_figures", "04_text")
  expect_setequal(list.files(), expected)
  expect_true(all(dir.exists(expected[-1])))
  expect_null(result$value)
  expect_false(result$visible)
  expect_match(text, "Created subdirectory:", fixed = TRUE)
})

test_that("use_daft creates missing parent directories at the requested destination", {
  local_project()

  text <- console_text(use_daft(dir = "projects/new analysis"))
  expected <- c("README.md",
                "01_data", "02_analysis", "03_figures", "04_text")

  expect_setequal(list.files(), "projects")
  expect_setequal(list.files("projects/new analysis"), expected)
  expect_true(all(dir.exists(file.path("projects/new analysis",
                                       expected[-1]))))
  expect_match(text, "Created directory:", fixed = TRUE)
})

test_that("use_daft respects custom names, templates and numbering", {
  local_project()

  console_text(use_daft(
    names = c("raw data", "results"),
    format = "{name}-{number}", number_format = "%03d"
  ))

  expected <- c("README.md", "raw data-001", "results-002")
  expect_setequal(list.files(), expected)
  expect_true(all(dir.exists(expected[-1])))

  console_text(use_daft(dir = "unnumbered",
                        names = c("source", "reports"),
                        format = "{name}"))
  expect_setequal(list.files("unnumbered"),
                  c("README.md", "reports", "source"))
  expect_true(all(dir.exists(file.path("unnumbered",
                                       c("reports", "source")))))
})

test_that("use_daft preserves existing contents and creates only missing directories", {
  local_project()
  dir.create("01_data")
  writeLines("Keep these measurements", "01_data/measurements.txt")
  writeLines("Keep these notes", "notes.txt")

  text <- console_text(use_daft())

  expect_match(text, "Subdirectory already exists:", fixed = TRUE)
  expect_match(text, "Created subdirectory:", fixed = TRUE)
  expect_true(all(dir.exists(c("01_data", "02_analysis", "03_figures", "04_text"))))
  expect_identical(readLines("01_data/measurements.txt"), "Keep these measurements")
  expect_identical(readLines("notes.txt"), "Keep these notes")

  before <- list.files(recursive = TRUE, include.dirs = TRUE, all.files = TRUE)
  text <- console_text(use_daft())
  expect_identical(list.files(recursive = TRUE, include.dirs = TRUE, all.files = TRUE), before)
  expect_identical(readLines("01_data/measurements.txt"), "Keep these measurements")
  expect_match(text, "Subdirectory already exists:", fixed = TRUE)
  expect_false(grepl("Created", text, fixed = TRUE))
})

test_that("use_daft throws an error for an empty set of directory names", {
  local_project()

  expect_error(use_daft(names = character()),
               "For custom scheme, you must provide")

})

test_that("alternative schemes respect the starting number", {
  local_project()
  console_text(use_daft(dir = "meta", scheme = "mdaft", start_with = 0))
  expected <- c("00_meta", "01_data", "02_analysis", "03_figures", "04_text")
  expect_setequal(list.files("meta"), c(expected, "README.md"))
  expect_true(all(dir.exists(file.path("meta", expected))))

  console_text(use_daft(dir = "short", scheme = "dat", start_with = 5))
  expected <- c("05_data", "06_analysis", "07_text")
  expect_setequal(list.files("short"), c(expected, "README.md"))
  expect_true(all(dir.exists(file.path("short", expected))))
})

test_that("custom names override a specified scheme", {
  local_project()
  console_text(use_daft(scheme = "mdaft", names = "results", start_with = 3))
  expect_setequal(list.files(), c("03_results", "README.md"))
  expect_true(dir.exists("03_results"))
})

test_that("project creation preserves an existing README byte for byte", {
  local_project()
  original <- charToRaw("# My project\n\nCustom documentation.\n")
  writeBin(original, "README.md")
  text <- console_text(use_daft())
  expect_match(text, "README.md file already exists, not overwriting.", fixed = TRUE)
  expect_identical(readBin("README.md", "raw", n = file.info("README.md")$size), original)
})
