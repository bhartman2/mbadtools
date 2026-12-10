# List the packages you want to attach attached when your meta-package loads
core_packages <- c(
  "tidyverse",
  "tidymodels",
  "conflicted",
  "ggfortify",
  "skimr",
  "GGally", 
  "gt",
  "ggh4x",
  "car",
  "lmtest",
  "patchwork",
  "bvartools",
  "vars",
  "vip",
  "pdp",
  "pre"
)

# Function to check which packages are already loaded
#' core_unloaded
#'
#' @returns a list of packages that have not been loaded yet
#' @export
#'

core_unloaded <- function() {
  search <- search()
  ins <- paste0("package:", core_packages)
  core_packages[!ins %in% search]
}

core_packages_display <- function() {
  print(core_packages)
}

# This function runs automatically whenever the package is loaded via library()
#' .onAttach
#'
#' @param libname character, name of library
#' @param pkgname character, name of package
#'
#' @returns package startup message, list of newly loaded packages in printable grid
#' @export
#'
.onAttach <- function(libname, pkgname) {
 
  conflicted::conflicts_prefer(
      dplyr::select,
      dplyr::filter,
      vip::vi,
      pdp::partial,
      patchwork::area,
      vars::fevd,
      vars::irf,
      recipes::step,
      recipes::update,
      pre::explain,
      strucchange::boundary,
      .quiet=TRUE)
  
  needed <- core_unloaded() 
  if (length(needed) == 0) return()

  # Create a clean header message
  packageStartupMessage(paste0("Loading mbadtools packages: "))

  
  # Format a nice printable grid of the loaded packages
  # (Simulating the tidyverse startup look)
  packageStartupMessage(paste(needed, collapse = "  "))
}
