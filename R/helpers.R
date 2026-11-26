#' @importFrom dplyr mutate select all_of
.add_file_info <- function(df) {

  df |>
    mutate(file_exists = file.exists(.data[["file"]]),
           file_mtime = file.info(.data[["file"]])$mtime,
           script_exists = file.exists(.data[["script"]]),
           script_mtime = file.info(.data[["script"]])$mtime)
    #select(-all_of(c("file_exists", "file_mtime", "script_exists", "script_mtime", "file_newer")))

}
