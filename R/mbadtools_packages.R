#' mbadtools_packages
#' 
#' displays the packages included with mbadtools
#'
#' @param include_self add mbadtools to the package names.
#'
#' @returns a character vector of package names
#' @aliases mbadtools_packages
#' @export
#'
#' @examples
#' 
#' mbadtools_packages()
#' 
mbadtools_packages = function (include_self = TRUE) 
{
  raw <- utils::packageDescription("mbadtools")$Imports
  imports <- strsplit(raw, ",")[[1]]
  parsed <- gsub("^\\s+|\\s+$", "", imports)
  names <- vapply(strsplit(parsed, "\\s+"), "[[", 1, FUN.VALUE = character(1))
  if (include_self) {
    names <- c(names, "mbadtools")
  }
  names
}
