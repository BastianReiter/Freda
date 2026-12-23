
#' CheckFREDAModule
#'
#' Check for correctness of FREDA module
#'
#' @param FREDAModule A ...
#'
#' @return \code{list} of messages
#'
#' @export
#'
#' @author Bastian Reiter
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
CheckFREDAModule <- function(FREDAModule)
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
{


  # Assert that:

  # META DATA:
  #   - All tables must have exactly one primary key feature (does not have to be populated in underlying data)
  #   - All tables must contain Seed or Root primary key (if seed primary key is missing)
  #   - Seed and Root Primary Keys must each be singular (ONE feature each)
  #   - There is at least one table containing seed and root feature(s)
  #   - Names of Primary and Foreign Key features should be equal across different tables

  # SETTINGS:
  #   - No "real" quotes (" instead of ') in expressions -> could cause problems


}
