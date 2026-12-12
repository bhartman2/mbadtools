<<<<<<< HEAD
#' ls_env
#'
#' #' Internal helper: list objects in an attached package env
#' 
#' @param env character name of environment
#'
#' @returns a list
#' 
=======
#' Internal helper: list objects in an attached package env
#'
#' @param env
#'
#' @returns a list
#'
>>>>>>> 4fb649ce8a2dab257cf32cb90bd0c4ecc3f34b53
ls_env <- function(env) {
  
  x <- ls(pos = env)
  
  if (identical(env, "package:dplyr")) {
    x <- setdiff(x, c("intersect", "setdiff", "setequal", "union"))
  }
  
  x
}

<<<<<<< HEAD
#' confirm_conflict
#' 
#' Internal helper: keep only genuine conflicts (same name, different functions)
#'
#' @param env character name of environment
#'
#' @returns a list
#' 
=======
#' Internal helper: keep only genuine conflicts (same name, different functions)
>>>>>>> 4fb649ce8a2dab257cf32cb90bd0c4ecc3f34b53
confirm_conflict <- function(packages, name) {
  objs <- purrr::map(packages, ~ get(name, pos = .x))
  objs <- purrr::keep(objs, is.function)
  if (length(objs) <= 1) return(NULL)
  
  objs <- objs[!duplicated(objs)]
  packages <- packages[!duplicated(packages)]
  if (length(objs) == 1) return(NULL)
  
  return(packages)
}

#' mbadtools_conflicts
#' 
#' reports conflicts generated in mbadtools
#'
#' @param only Set this to a character vector to restrict to conflicts only with these packages.
#'
#' @returns a structure of conflicts
#' @importFrom formula.tools invert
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
  objs <- formula.tools::invert(lapply(envs, ls_env))
  conflicts <- purrr::keep(objs, ~length(.x) > 1)
  tidy_names <- paste0("package:", mbadtools_packages())
  conflicts <- purrr::keep(conflicts, ~any(.x %in% tidy_names))
  conflict_funs <- purrr::imap(conflicts, confirm_conflict)
  conflict_funs <- purrr::compact(conflict_funs)
  structure(conflict_funs, class = "mbadtools_conflicts")
}

