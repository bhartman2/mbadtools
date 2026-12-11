#' Internal helper: list objects in an attached package env
#' ls_env
#'
#' @param env environment name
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

#' Internal helper: keep only genuine conflicts (same name, different functions)
confirm_conflict <- function(packages, name) {
  objs <- purrr::map(packages, ~ get(name, pos = .x))
  objs <- purrr::keep(objs, is.function)
  if (length(objs) <= 1) return(NULL)
  
  objs <- objs[!duplicated(objs)]
  packages <- packages[!duplicated(packages)]
  if (length(objs) == 1) return(NULL)
  
  packages
}

#' mbadtools_conflicts
#'
#' @param only Set this to a character vector to restrict to conflicts only with these packages.
#'
#' @returns a structure of conflicts
#' 
#' @aliases mbadtools_conflicts
#' @export
#'
#' @examples
#' 
#' mbadtools_conflicts()
#' 
mbadtools_conflicts = function (only = NULL) 
{
  envs <- grep("^package:", search(), value = TRUE)
  envs <- purrr::set_names(envs)
  if (!is.null(only)) {
    only <- union(only, mbadtools_packages())
    envs <- envs[names(envs) %in% paste0("package:", only)]
  }
  objs <- formula.tools::invert(lapply(envs, ls_env))
  conflicts <- purrr::keep(objs, ~length(.x) > 1)
  tidy_names <- paste0("package:", mbadtools_packages())
  conflicts <- purrr::keep(conflicts, ~any(.x %in% tidy_names))
  conflict_funs <- purrr::imap(conflicts, tidyverse::confirm_conflict)
  conflict_funs <- purrr::compact(conflict_funs)
  structure(conflict_funs, class = "mbadtools_conflicts")
}

