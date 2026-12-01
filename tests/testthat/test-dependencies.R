
test_that("basic dependencies are detected", {
  local_project()
  make_project()

  text <- console_text(daft_deps("figure.pdf"))

  for(t in c("File: x ! figure.pdf",
             "Produced by script: analysis/nested/plot.R",
             "  File: x ! clean.csv",
             "  Produced by script: analysis/prepare.R",
             "    File: x raw.csv")) {
    expect_match(text, t, fixed = TRUE)
  }

  text <- console_text(daft_show("figure.pdf"))
  expect_match(text, "invalidated because one or more", fixed = TRUE)

})

test_that("newer prerequisites invalidate files", {
  local_project()
  make_project()

  writeLines("1", "clean.csv")
  writeLines("1", "figure.pdf")
  writeLines("1", "raw.csv")
  Sys.setFileTime("raw.csv", Sys.time() + 3)
  Sys.setFileTime("clean.csv", Sys.time() + 1)
  Sys.setFileTime("figure.pdf", Sys.time() + 2)

  expect_no_warning(text <- console_text(daft_deps("figure.pdf")))
  for(t in c("File: ! figure.pdf",
             "File: ! clean.csv",
             "File: v raw.csv")) {
    
    expect_match(text, t, fixed = TRUE)
  }
  expect_no_match(text, "File: v figure.pdf", fixed = TRUE)
})


test_that("met dependencies are not raising any errors", {
  local_project()
  make_project()

  writeLines("1", "raw.csv")
  writeLines("1", "clean.csv")
  writeLines("1", "figure.pdf")
  Sys.setFileTime("raw.csv", Sys.time() + 1)
  Sys.setFileTime("clean.csv", Sys.time() + 2)
  Sys.setFileTime("figure.pdf", Sys.time() + 3)
  expect_no_warning(text <- console_text(daft_deps("figure.pdf")))
  for(t in c("File: v figure.pdf",
             "File: v clean.csv",
             "File: v raw.csv")) {
    
    expect_match(text, t, fixed = TRUE)
  }
  expect_no_match(text, "File: !", fixed = TRUE)
})

test_that("circular dependencies are detected", {
  local_project()
  make_project()

  console_text(daft_new_script("circular.R", description = "Circular",
                  inputs = list("clean.csv"),
                  outputs = list("raw.csv")))
  expect_warning(text <- console_text(daft_deps("figure.pdf")),
                 "Dependency cycle detected", fixed = TRUE)
  expect_match(text, "Cyclic dependency detected", fixed = TRUE)
  expect_match(text, "clean.csv . raw.csv . clean.csv", fixed = FALSE)

})

test_that("file dependent on a single script is correctly invalidated", {
  local_project()
  make_project()

  console_text(daft_new_script("single.R", description = "Single",
                  outputs = list("single.csv")))

  writeLines("1", "single.csv")
  expect_match(console_text(daft_deps("single.csv")),
               "File: v single.csv", fixed = TRUE)

  Sys.setFileTime("single.R", Sys.time() + 1)
  expect_match(console_text(daft_deps("single.csv")),
               "File: ! single.csv", fixed = TRUE)
})

test_that("files produced by multiple scripts are detected", {
  local_project()
  make_project()

  console_text(daft_new_script("multi1.R", description = "Multi1",
                  outputs = list("clean.csv")))
  text <- console_text(daft_show("clean.csv"))
  expect_match(text, "File is declared as output in multiple scripts",
               fixed = TRUE)

})
