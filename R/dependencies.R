# here we are going to use Kahn's algorithm to check the dependencies for
# cyclic dependencies and to find if any are invalidated because the
# previous nodes are younger, for example, or because a file is missing.

#' @importFrom cli cli_abort cli_warn
kahn <- function(edges) {

  nodes <- unique(c(edges$from, edges$to))

  n <- length(nodes)
  from_id <- match(edges$from, nodes)
  to_id   <- match(edges$to, nodes)

  # how many times does each node appear in the to_id vector
  indegree <- tabulate(to_id, nbins = n)
  successors <- split(to_id, factor(from_id, levels = seq_len(n)))

  # queu holds our results: the order in which to traverse the graph
  queue <- integer(n)

  # which ndes already have no dependencies, i.e. indegree == 0
  done <- which(indegree == 0L)
  queue[seq_along(done)] <- done

  head <- 1L
  tail <- length(done)

  while(head <= tail) {
    # we take a look at the first node in the queue
    node <- queue[head]
    # and move haed one step forw.
    head <- head + 1L

    # we decrease the degree of all sucessors of the current node by 1
    # that is - we remove the dependency on nodes which are done
    for (successor in successors[[node]]) {
      indegree[successor] <- indegree[successor] - 1L
      # ok, if that was the last dependency, we can
      # add it to the ready queue
      if (indegree[successor] == 0L) {
        tail <- tail + 1L
        queue[tail] <- successor
      }
    }
  }

  blocked <- NULL
  if(tail < n) {
    blocked <- nodes[indegree > 0L]
    cli_warn(
      "Dependency cycle detected. Affected files: {paste(blocked, collapse = ', ')}"
    )
  }

  ret <- list(
    order = nodes[queue],
    error = if(tail < n) "Dependency cycle detected." else NULL,
    blocked = blocked
  )

  ret
}

#' @importFrom dplyr mutate select distinct
files_to_edges <- function(file_df) {
  inputs  <- file_df[file_df$type == "input", ]
  outputs <- file_df[file_df$type == "output", ]

  from <- inputs |>
    mutate(from = file) |>
    select(from, script)
  to <- outputs |>
    mutate(to = file) |>
    select(script, to)
  edges <- merge(from, to, by = "script") |>
    select(from, to) |>
    distinct()
  edges
}

.get_deps <- function(edges) {
  lapply(set_names(unique(edges$to)), \(f) {
    unique(edges[edges$to == f, ][["from"]])
  })
}


.check_missing <- function(node, files_mtimes) {
  if(is.na(files_mtimes[[node]])) {
    return(list(list(
      reason = "missing"
    )))
  }
  return(NULL)
}

.check_deps <- function(node, deps, files_mtimes, invalidated) {
  .inv <- list()

  for(dep in deps[[node]]) {
    # missing or younger
    if(is.na(files_mtimes[[dep]])) {
      .inv <- c(.inv, list(list(reason = "prerequisite missing",
                           prerequisite = dep)))
    } else if(!is.na(files_mtimes[[node]]) &&
              files_mtimes[[dep]] > files_mtimes[[node]]) {
      .inv <- c(.inv, list(list(reason = "prerequisite younger",
                           prerequisite = dep)))
    } else if(dep %in% names(invalidated)) {
      # also, if the dependency is already invalidated
      .inv <- c(.inv, list(list(reason = "prerequisite invalidated",
                           prerequisite = dep)))
    }
  }

  if(length(.inv) == 0L) {
    return(NULL)
  }

  .inv
}

.check_script <- function(node, produced_by, script_mtimes, files_mtimes) {

  # file can be missing
  if(is.na(files_mtimes[[node]])) {
    return(NULL)
  }

  script <- produced_by[[node]]
  # scripts never are missing

  if(script_mtimes[[script]] > files_mtimes[[node]]) {
    return(list(list(
      reason = "script younger",
      script = script
    )))
  }
  return(NULL)
}

# check whether there are multiple scripts that declare a file as output
#' @importFrom dplyr filter select distinct pull
.check_duplicated_script_producers <- function(file, file_df) {
  # check that combinations 
  scripts <- file_df |>
    filter(file == !!file, type == "output") |>
    select(script) |>
    distinct() |>
    pull(script)
  if(length(scripts) > 1L) {
    return(list(list(
      reason = "multiple scripts produce this file",
      scripts = scripts
    )))
  }
  return(NULL)
}

#' @importFrom rlang set_names
#' @importFrom dplyr select distinct
# we can assume that:
#  1. any script file is not missing, because the data are read from the
#  script files directly
#  2. if an input/output file is missing, then the mtime is NA
#  3. there is a unique mtime for each file
check_invalidated <- function(file_df) {

  inputs  <- file_df[file_df$type == "input", ]
  outputs <- file_df[file_df$type == "output", ]

  files <- unique(c(inputs$file, outputs$file))
  files_mtimes <- lapply(set_names(files), \(f) {
    unique(file_df[file_df$file == f, ][["file_mtime"]])
  })

  # which scripts produce which file?
  # there can only be one, we checked it
  produced_by <- set_names(outputs$script, outputs$file)

  script_mtimes <- lapply(set_names(unique(file_df$script)), \(s) {
    unique(file_df[file_df$script == s, ][["script_mtime"]])
  })

  ret <- list(
    payload = NULL,
    error = NULL
  )

  # now create the graph. We only create edges between the individual
  # files.
  edges <- files_to_edges(file_df)

  # get dependencies for each file
  deps  <- .get_deps(edges)

  tmp <- kahn(edges) 

  # the error from kahn() is only the cyclic dependency error
  #if(!is.null(tmp$error)) { return(tmp) }

  queue <- tmp$order
  blocked <- tmp$blocked

  # we need to add dependency checking for outputs that are produced by
  # scripts without inputs and which are not prerequisites for any other
  # outputs, as they are not in the queue (alternative: build the graph.
  queue <- c(queue, setdiff(files, queue))

  invalidated <- list()

  for(i in seq_along(queue)) {
    node <- queue[i]

    .inv <- list()

    # if the file is produced by multiple scripts, 
    # we also don't need to check further
    .inv$multiple_scripts <- .check_duplicated_script_producers(node, file_df)

    # if the file is missing, it is automatically invalidated
    .inv$missing <- .check_missing(node, files_mtimes)

    # are any prerequisites of this node younger than the node itself? 
    # If so, we mark it as invalidated.
    if(node %in% names(deps)) {
      .inv$deps <- .check_deps(node, deps, files_mtimes, invalidated)
    }

    # also check the scripts which produce this node. If any of them are
    # younger than the node, we mark it as invalidated.
    if(node %in% names(produced_by)) {
      .inv$script <- .check_script(node, produced_by, script_mtimes, files_mtimes)
    }

    if(node %in% blocked) {
      .inv$blocked <- list(list(
        reason = "dependency cycle detected",
        blocked = blocked
      ))
    }

    if(length(.inv) > 0L) {
      invalidated[[node]] <- .inv
    }
  }

  invalidated
}
