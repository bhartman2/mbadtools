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
#' @param packages character vector of package names
#' @param name character name of the function to check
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
#' 
#' @export
format.mbadtools_conflicts <- function(x, ...) {
  if (length(x) == 0) return("")

  pkgs <- lapply(x, function(p) gsub("^package:", "", p))
  winner <- format(paste0(vapply(pkgs, `[[`, character(1), 1), "::", names(pkgs), "()"))
  masked <- vapply(seq_along(pkgs), function(i) {
    paste0(pkgs[[i]][-1], "::", names(pkgs)[i], "()", collapse = ", ")
  }, character(1))

  bullets <- paste0("x ", winner, " masks ", masked)
  paste(c("-- Conflicts --", bullets), collapse = "\n")
}

#' print.mbadtools_conflicts
#' 
#' S3 method for printing mbadtools_conflicts objects
#' 
#' @param x An mbadtools_conflicts object
#' @param ... Additional arguments (currently unused)
#' 
#' @export
print.mbadtools_conflicts <- function(x, ...) {
  if (length(x) == 0) {
    message("No conflicts found.")
  } else {
    cat(format(x), "\n", sep = "")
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

# Inside mbadtools_conflicts(), after building conflict_funs:
if (".conflicts" %in% search()) {
  resolved <- ls(".conflicts")
  conflict_funs <- conflict_funs[!names(conflict_funs) %in% resolved]
}

  structure(conflict_funs, class = "mbadtools_conflicts")
}

