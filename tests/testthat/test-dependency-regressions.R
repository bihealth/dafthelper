# Explicit timestamps keep graph tests independent of clock and filesystem precision.
dependency_rows <- function(file, script, type, file_time, script_time = 0) {
  tibble::tibble(
    file = file, script = script, type = type,
    file_mtime = as.POSIXct(file_time, origin = "2000-01-01", tz = "UTC"),
    script_mtime = as.POSIXct(script_time, origin = "2000-01-01", tz = "UTC")
  )
}

test_that("topological ordering respects every edge without duplicating nodes", {
  edges <- data.frame(from = c("raw", "raw", "left", "right", "raw"),
                      to = c("left", "right", "final", "final", "left"))
  result <- kahn(edges)
  expect_null(result$error)
  expect_null(result$blocked)
  expect_setequal(result$order, c("raw", "left", "right", "final"))
  expect_length(result$order, 4L)
  expect_true(all(match(edges$from, result$order) < match(edges$to, result$order)))
})

test_that("empty graphs and projects have no invalidations", {
  local_project()
  result <- kahn(data.frame(from = character(), to = character()))
  expect_identical(result$order, character())
  expect_null(result$error)
  expect_null(result$blocked)
  expect_identical(check_invalidated(daft_files()), list())
  expect_identical(console_text(expect_null(daft_deps())), "")
})

test_that("equal timestamps do not invalidate an output", {
  df <- dependency_rows(c("raw", "result"), "analysis.R", c("input", "output"),
                        file_time = c(10, 10), script_time = 10)
  expect_identical(check_invalidated(df), list())
})

test_that("a newer script invalidates its output and downstream consumers", {
  df <- dependency_rows(
    c("raw", "intermediate", "intermediate", "final"),
    c("prepare.R", "prepare.R", "plot.R", "plot.R"),
    c("input", "output", "input", "output"),
    file_time = c(10, 20, 20, 30), script_time = c(25, 25, 0, 0)
  )
  result <- check_invalidated(df)
  expect_setequal(names(result), c("intermediate", "final"))
  expect_identical(result$intermediate$script,
                   list(list(reason = "script younger", script = "prepare.R")))
  expect_identical(result$final$deps,
                   list(list(reason = "prerequisite invalidated", prerequisite = "intermediate")))
  expect_identical(check_invalidated(df[nrow(df):1, ]), result)
})

test_that("missing prerequisites are distinguished from newer prerequisites", {
  df <- dependency_rows(c("raw", "result"), "analysis.R", c("input", "output"),
                        file_time = c(NA_real_, 10))
  result <- check_invalidated(df)
  expect_identical(result$raw$missing, list(list(reason = "missing")))
  expect_identical(result$result$deps,
                   list(list(reason = "prerequisite missing", prerequisite = "raw")))
})

test_that("missing outputs with existing inputs are reported without crashing", {
  df <- dependency_rows(c("raw", "result"), "analysis.R", c("input", "output"),
                        file_time = c(10, NA_real_))
  # This must return a missing-file diagnosis, not fail on an NA comparison.
  result <- check_invalidated(df)
  expect_identical(result$result$missing, list(list(reason = "missing")))
  expect_null(result$raw)
})

test_that("isolated inputs and outputs are checked without graph edges", {
  df <- dependency_rows(c("missing-input", "missing-output", "stale-output"),
                        c("consumer.R", "producer.R", "other.R"),
                        c("input", "output", "output"),
                        file_time = c(NA_real_, NA_real_, 10), script_time = c(0, 0, 20))
  expect_equal(nrow(files_to_edges(df)), 0L)
  result <- check_invalidated(df)
  expect_setequal(names(result), df$file)
  expect_identical(result[["missing-input"]]$missing, list(list(reason = "missing")))
  expect_identical(result[["missing-output"]]$missing, list(list(reason = "missing")))
  expect_identical(result[["stale-output"]]$script,
                   list(list(reason = "script younger", script = "other.R")))
})

test_that("duplicate declarations do not create duplicate edges or multiple producers", {
  df <- dependency_rows(c("raw", "raw", "result", "result"), "analysis.R",
                        c("input", "input", "output", "output"), file_time = 10)
  edges <- files_to_edges(df)
  expect_equal(nrow(edges), 1L)
  expect_identical(edges$from, "raw")
  expect_identical(edges$to, "result")
  expect_identical(check_invalidated(df), list())
})

test_that("multiple producer diagnostics identify the scripts and propagate downstream", {
  df <- dependency_rows(c("shared", "shared", "shared", "final"),
                        c("first.R", "second.R", "consumer.R", "consumer.R"),
                        c("output", "output", "input", "output"),
                        file_time = c(10, 10, 10, 20))
  result <- check_invalidated(df)
  expect_setequal(result$shared$multiple_scripts[[1]]$scripts, c("first.R", "second.R"))
  expect_identical(result$final$deps,
                   list(list(reason = "prerequisite invalidated", prerequisite = "shared")))
})

test_that("cycles block their descendants but leave independent components valid", {
  df <- dependency_rows(c("a", "b", "b", "a", "b", "final", "raw", "independent"),
                        rep(c("ab.R", "ba.R", "final.R", "independent.R"), each = 2),
                        rep(c("input", "output"), 4), file_time = 10)
  expect_warning(result <- check_invalidated(df), "Dependency cycle detected", fixed = TRUE)
  expect_setequal(names(result), c("a", "b", "final"))
  for (file in c("a", "b", "final")) {
    expect_setequal(result[[file]]$blocked[[1]]$blocked, c("a", "b", "final"))
  }
  expect_null(result$raw)
  expect_null(result$independent)
  expect_warning(reversed <- check_invalidated(df[nrow(df):1, ]),
                 "Dependency cycle detected", fixed = TRUE)
  expect_setequal(names(reversed), names(result))
})

test_that("a missing self-dependent file retains both missing and cycle diagnoses", {
  df <- dependency_rows(c("self", "self"), "self.R", c("input", "output"),
                        file_time = NA_real_)
  expect_warning(result <- check_invalidated(df), "Dependency cycle detected", fixed = TRUE)
  expect_identical(result$self$missing, list(list(reason = "missing")))
  expect_identical(result$self$blocked[[1]]$blocked, "self")
})

test_that("shared dependencies in separate branches are not reported as cycles", {
  local_project()
  write_header("left.R", list(inputs = list("raw.csv"), outputs = list("left.csv")))
  write_header("right.R", list(inputs = list("raw.csv"), outputs = list("right.csv")))
  write_header("final.R", list(inputs = list("left.csv", "right.csv"), outputs = list("final.csv")))
  expect_no_warning(text <- console_text(daft_deps("final.csv")))
  expect_no_match(text, "Cyclic dependency", fixed = TRUE)
  for (file in c("raw.csv", "left.csv", "right.csv", "final.csv")) {
    expect_match(text, file, fixed = TRUE)
  }
})

test_that("dependency display continues after an undeclared file", {
  local_project()
  write_header("producer.R", list(outputs = list("result.csv")))
  text <- console_text(result <- withVisible(daft_deps(c("unknown.csv", "result.csv"))))
  expect_match(text, "not declared", fixed = TRUE)
  expect_match(text, "Produced by script: producer.R", fixed = TRUE)
  expect_null(result$value)
  expect_false(result$visible)
})

test_that("find validates against prerequisites outside its search results", {
  local_project()
  write_header("producer.R", list(inputs = list("raw.csv"), outputs = list("result.csv")))
  writeLines("raw", "raw.csv")
  writeLines("result", "result.csv")
  epoch <- as.POSIXct("2000-01-01", tz = "UTC")
  expect_true(Sys.setFileTime("producer.R", epoch))
  expect_true(Sys.setFileTime("result.csv", epoch + 10))
  expect_true(Sys.setFileTime("raw.csv", epoch + 20))
  shown <- console_text(daft_show("result.csv"))
  found <- console_text(result <- daft_find("^result\\.csv$"))
  expect_identical(found, shown)
  expect_match(gsub("[[:space:]]+", " ", found),
               "prerequisites are invalidated or newer", fixed = TRUE)
  expect_identical(result$file, "result.csv")
})
