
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
  #   - All tables must contain seed primary key
  #   - Seed Primary Key must be singular (ONE feature)
  #   - There is at least one table containing seed and root feature(s)
  #   - Names of Primary and Foreign Key features should be equal across different tables

  # SETTINGS:
  #   - No "real" quotes (" instead of ') in expressions -> could cause problems


}
