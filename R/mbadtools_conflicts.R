#' ls_env
#'
#' #' Internal helper: list objects in an attached package env
#' 
#' @param env character name of environment
#'
#' @returns a list
#' 
ls_env <- function(env) {
  
  x <- ls(pos = env)
  
  if (identical(env, "package:dplyr")) {
    x <- setdiff(x, c("intersect", "setdiff", "setequal", "union"))
  }
  
  x
}

#' confirm_conflict
#' 
#' Internal helper: keep only genuine conflicts (same name, different functions)
#'
#' @param env character name of environment
#'
#' @returns a list
#' 
confirm_conflict <- function(packages, name) {
  objs <- purrr::map(packages, ~ get(name, pos = .x))
  objs <- purrr::keep(objs, is.function)
  if (length(objs) <= 1) return(NULL)
  
  objs <- objs[!duplicated(objs)]
  packages <- packages[!duplicated(packages)]
  if (length(objs) == 1) return(NULL)
  
  return(packages)
}

#' invert
#' 
#'  Internal helper: invert a named list of character vectors
#'
#' @param x A named list of character vectors
#' 
#' @returns A named list mapping values back to the names of `x`
#' 
invert <- function(x) {
  if (length(x) == 0) return(list())
  stacked <- utils::stack(x)
  tapply(as.character(stacked$ind), stacked$values, list)
}

#' format.mbadtools_conflicts
#' 
#' S3 method for formatting mbadtools_conflicts objects
#' 
#' @param x An mbadtools_conflicts object
#' @param ... Additional arguments (currently unused)
#' @param startup Logical indicating if called during startup
#' 
#' @export
format.mbadtools_conflicts <- function(x, ..., startup = FALSE) {
  if (length(x) == 0) return("")

  pkgs <- purrr::map(x, ~ gsub("^package:", "", .x))
  winner <- purrr::map_chr(pkgs, 1)
  funs <- format(paste0(
    cli::col_green(names(x)),
    "()"
  ))

  bullets <- paste0(
    cli::symbol$cross, " ",
    funs, " masks ",
    purrr::map_chr(pkgs, function(p) {
      paste0(cli::col_blue(p[-1]), "::", names(x)[match(list(p), pkgs)], "()", collapse = ", ")
    })
  )

  # Simpler per-conflict formatting using purrr::imap_chr:
  bullets <- purrr::imap_chr(pkgs, function(p, fn) {
    masked <- paste0(cli::col_blue(p[-1]), "::", fn, "()", collapse = ", ")
    paste0(
      cli::col_red(cli::symbol$cross), " ",
      cli::col_blue(p[[1]]), "::", cli::col_green(paste0(fn, "()")),
      " masks ", masked
    )
  })

  header <- cli::rule(
    left = cli::style_bold("Conflicts"),
    right = "mbadtools_conflicts()"
  )

  paste0(header, "\n", paste(bullets, collapse = "\n"))
}

#' print.mbadtools_conflicts
#' 
#' S3 method for printing mbadtools_conflicts objects
#' 
#' @param x An mbadtools_conflicts object
#' @param ... Additional arguments (currently unused)
#' @param startup Logical indicating if called during startup
#' 
#' @export
print.mbadtools_conflicts <- function(x, ..., startup = FALSE) {
  if (length(x) == 0) {
    cli::cli_alert_success("No conflicts found.")
  } else {
    cat(format(x, ..., startup = startup), "\n", sep = "")
  }
  invisible(x)
}


#' mbadtools_conflicts
#' 
#' reports conflicts generated in mbadtools
#'
#' @param only Set this to a character vector to restrict to conflicts only with these packages.
#'
#' @returns a structure of conflicts
#' @aliases mbadtools_conflicts
#' @export
#' 
mbadtools_conflicts = function (only = NULL) 
{
  envs <- grep("^package:", search(), value = TRUE)
  envs <- purrr::set_names(envs, envs)
  if (!is.null(only)) {
    only <- union(only, mbadtools_packages())
    envs <- envs[names(envs) %in% paste0("package:", only)]
  }
  objs <- invert(lapply(envs, ls_env))
  conflicts <- purrr::keep(objs, ~length(.x) > 1)
  tidy_names <- paste0("package:", mbadtools_packages())
  conflicts <- purrr::keep(conflicts, ~any(.x %in% tidy_names))
  conflict_funs <- purrr::imap(conflicts, confirm_conflict)
  conflict_funs <- purrr::compact(conflict_funs)
  structure(conflict_funs, class = "mbadtools_conflicts")
}

