daft_theme <- list(
  ".daft-file" = list(
    color = "cyan",
    "font-weight" = "bold"
  ),
  ".daft-output" = list(
    color = "green",
    "font-weight" = "bold"
  ),
  ".daft-input" = list(
    color = "blue",
    "font-weight" = "bold"
  ),
  ".daft-muted" = list(
    color = "grey"
  )
)

.file_header <- function(file, prefix="File", mark="") {
  cli_rule(left = "{.strong {prefix}: {.file {file}} {mark}}")
}

.alert_undeclared <- function(file=NULL) {
  if(is.null(file)) {
    cli_alert_warning(
      "File is not declared as input or output in any script.\n")
  } else {
    cli_alert_warning(
      "File {.file {file}} is not declared as input or output in any script.")
  }
}


.alert_multoutput <- function(scripts) {
  mark <- .mark("multiple_scripts")
  cli_text("{mark} File is declared as output in multiple scripts:\n")
  for(i in scripts) {
    cli_text("- {.file {i}}")
  }
}

.alert_invalidated <- function(file, invalidated) {
  if("missing" %in% names(invalidated)) {
    mark <- .mark("missing")
    cli_text("{mark} {.emph File is missing.}")
  }

  if("blocked" %in% names(invalidated)) {
    mark <- .mark("blocked")
    cli_text(paste(
      "{mark} {.emph This file is invalidated because",
      "a cyclic dependency was detected in its prerequisites.",
      "Use {.code daft_deps(\"{file}\")} to see the dependency tree.}"))
  }

  if("deps" %in% names(invalidated)) {
    mark <- .mark("invalidated")
    cli_text(paste(
      "{mark} {.emph This file is invalidated because",
      "one or more of its prerequisites are invalidated or newer.}"))
  }

  if("script" %in% names(invalidated)) {
    mark <- .mark("script")
    cli_text(paste(
      "{mark} {.emph This file is invalidated because",
      "the script that produces it is newer.}"))
  }

  if("multiple_scripts" %in% names(invalidated)) {
    mark <- .mark("multiple_scripts")
    cli_text("{mark} File is declared as output in multiple scripts\n")
  }
}

.print_scripts <- function(df) {
  for(i in seq_len(nrow(df))) {
    script <- df$script[i]
    description <- df$description[i]
    cli_text("- {.file {script}}:")
    d <- cli_div(theme = list(div = list("margin-left" = 2)))
    cli_text("{.description {description}}")
    cli_end(d)
  }
}

.print_files <- function(flist, invalidated = NULL) {
  .d <- cli_div(theme = list(div = list("margin-left" = 2)))
  for(input in flist) {
    if(!is.null(invalidated)) {
      mark <- .validation_mark(input$file, invalidated[[input$file]])
    } else {
      mark <- .file_exists_mark(input$file)
    }
    cli_text("  - {mark} {.file {input$file}}: {input$description}")
  }
  cli_end(.d)
}

#' @importFrom dplyr .data
#' @importFrom cli cli_text cli_alert_warning cli_div cli_rule cli_end symbol
.show_one_file <- function(file, file_df = NULL, invalidated = NULL) {
  cli_div(theme = daft_theme)
  query_file <- file

  if(is.null(file_df)) {
    file_df <- daft_files()
  }

  if(is.null(invalidated)) {
    invalidated <- check_invalidated(file_df)
  }

  if(file %in% file_df$script) {
    .print_script_file(file, invalidated)
    return(invisible(NULL))
  }

  invalidated <- invalidated[[file]]

  exists <- file.exists(file)
  mark <- .validation_mark(file, invalidated)

  df <- file_df |>
      filter(file == query_file)

  .file_header(file, mark = mark)
  d0 <- cli_div(theme = list(div = list("margin-left" = 2)))

  input_rows  <- filter(df, .data[["type"]] == "input")
  output_rows <- filter(df, .data[["type"]] == "output")

  w <- options()$width - 6

  # show which files produce the file as output
# if(nrow(output_rows) > 1) {
#   .alert_multoutput(output_rows)
# } 

  if(length(invalidated) > 0L) {
    .alert_invalidated(query_file, invalidated)
  }

  if(nrow(output_rows) + nrow(input_rows) == 0) {
    .alert_undeclared()
    return(invisible(NULL))
  }

  if(nrow(output_rows) > 0) {
    cli_text("{.daft-output {symbol$arrow_left} Declared as output in:}")
    .print_scripts(output_rows)
  } else {
    cli_text("{.daft-muted Not produced as output in any script.}")
  }

  # show in which scripts file is used as input
  if(nrow(input_rows) > 0) {
    cli_text("{.daft-input {symbol$arrow_right} Used as input in:}")
    .print_scripts(input_rows)
  } else {
    cli_text("{.emph Not declared as input in any script.}")
  }

}

.file_exists_mark <- function(file) {
  if(file.exists(file)) {
    cli::col_green(cli::symbol$tick)
  } else {
    cli::col_red(cli::symbol$cross)
  }
}

.validation_mark <- function(file, invalidated) {
  exists <- file.exists(file)

  if(length(invalidated) == 0L && exists) {
    mark <- .mark("ok")
    return(mark)
  } 
  mark <- ""

  if("missing" %in% names(invalidated) || !exists) {
    mark <- paste(mark, .mark("missing"))
  } 

  if("blocked" %in% names(invalidated)) {
    mark <- paste(mark, .mark("blocked"))
  } 

  if("script" %in% names(invalidated) || 
     "deps" %in% names(invalidated)) {
    mark <- paste(mark, .mark("invalidated"))
  }

  if("multiple_scripts" %in% names(invalidated)) {
    mark <- paste(mark, .mark("multiple_scripts"))
  } 

  # anything left not specified above?
  if(length(setdiff(names(invalidated),
    c("missing", "script", "deps", "blocked", "multiple_scripts"))) > 0L) {
    mark <- paste(mark, .mark("invalidated"))
  }

  mark <- trimws(mark)
  mark
}

.mark <- function(marktype = "ok") {
  if(marktype == "ok") {
    mark <- cli::col_green(cli::symbol$tick)
  } else if(marktype == "missing") {
    mark <- cli::col_red(cli::symbol$cross)
  } else if(marktype == "invalidated") {
    mark <- cli::col_red(cli::symbol$warning)
  } else if(marktype == "script") {
    mark <- cli::col_red(cli::symbol$warning)
  } else if(marktype == "deps") {
    mark <- cli::col_red(cli::symbol$warning)
  } else if(marktype == "multiple_scripts") {
    mark <- cli::col_red(cli::symbol$warning)
  } else if(marktype == "blocked") {
    mark <- cli::col_red("\U2672")
  } else {
    mark <- ""
  }
  mark
}


.print_script_file <- function(script_file, invalidated=NULL) {
  .file_header(script_file, prefix = "Script")
  header <- daft_get_header(script_file)

  if(is.null(header)) {
    cli_alert_warning("No YAML header found in script file: {.file {script_file}}")
    return(invisible(NULL))
  }

  if(!is.null(header$description)) {
    cli_text("{.field Description:}")
    cli_div(theme = list(div = list("margin-left" = 2)))
    cli_text("{header$description}")
    cli_end()
  }

  if(!is.null(header$params)) {
    cli_text("{.field Parameters:}")
    cli_div(theme = list(div = list("margin-left" = 2)))
    for(param in names(header$params)) {
      value <- header$params[[param]]
      if(is.list(value) && !is.null(value$value)) {
        value <- value$value
      }
      cli_text("  - {.var {param}}: {value}")
    }
    cli_end()
  }
  if(!is.null(header$inputs)) {
    cli_text("{.field Inputs:}")
    .print_files(header$inputs, invalidated)
  }
  if(!is.null(header$outputs)) {
    cli_text("{.field Outputs:}")
    .print_files(header$outputs, invalidated)
  }
}

.clock_mark <- function(mtime1, mtime2) {
  if(is.na(mtime1) || is.na(mtime2)) {
    return("")
  }

  if(mtime1 > mtime2) {
    return(cli::col_red("\U23F1"))
  } else {
    return(cli::col_green("\U23F1"))
  }
}

.rel_time <- function(mtime1, mtime2=NULL, format="(%s ago)") {
  if(is.null(mtime2)) {
    mtime2 <- Sys.time()
  }

  if(is.na(mtime1) || is.na(mtime2)) {
    return("")
  }

  diff <- difftime(mtime2, mtime1, units = "secs")

  if(diff < 60) {
    ret <- paste0(round(diff), "s")
  } else if(diff < 3600) {
    ret <- paste0(round(diff / 60), "m")
  } else if(diff < 86400) {
    ret <- paste0(round(diff / 3600), "h")
  } else {
    ret <- paste0(round(diff / 86400), "d")
  }
  ret <- sprintf(format, ret)
  ret
}


.recursive_dep_print <- function(file, file_df, edges, invalidated, seen = c()) {

  script <- file_df[file_df$file == file
                    & file_df$type == "output", ][["script"]]

  mark <- .validation_mark(file, invalidated[[file]])
  mtime <- file.info(file)$mtime
  relmtime <- .rel_time(mtime, Sys.time())

  cli_text("File: {mark} {.file {file}} {.emph {relmtime}}")

  if(file %in% seen) {
    mark <- cli::col_red(cli::symbol$warning)
    cli_text("{mark} {.emph Cyclic dependency detected:}")
    first <- match(file, seen)
    text <- paste(c(seen[first:length(seen)], file), collapse = " → ")
    cli_text("{.emph {text}}")
    return(invisible(NULL))
  }

  for(s in script) {
    cli_text("Produced by script: {.file {s}}")
  }

  deps <- edges[edges$to == file, ][["from"]]

  seen <- c(seen, file)
  for(dep in deps) {
    .d <- cli_div(theme = list(div = list("margin-left" = 2)))
    .recursive_dep_print(dep, file_df, edges, invalidated, seen = seen)
    cli_end(.d)
  }

}

#' Show the dependencies of a file
#'
#' Show the dependencies of a file, including which scripts produce it.
#' 
#' This function recursively shows the dependencies of a file, including
#' which scripts produce it and which files it depends on. It also
#' indicates whether the file is invalidated due to missing prerequisites
#' or newer scripts.
#'
#' The list includes small icons for each file, indicating whether the file
#' exists (green check mark), is missing (red cross), or is invalidated
#' (yellow warning sign). Also, for each file, the relative time since it
#' was last modified is shown.
#' @param files The file names to show dependencies for. If NULL, 
#'        show dependencies for all files.
#' @export
daft_deps <- function(files = NULL) {

  file_df <- daft_files()

  if(is.null(files)) {
    files <- unique(file_df$file)
  }

  invalidated <- check_invalidated(file_df)
  edges <- files_to_edges(file_df)

  for(file in files) {
    if(!file %in% file_df$file) {
      .alert_undeclared(file)
      next
    }

    .file_header(file, prefix = "File")
    .recursive_dep_print(file, file_df, edges, invalidated)
  }
}
