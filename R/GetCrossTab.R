
#' GetCrossTab
#'
#' Perform cross tabulation with arbitrary number of table features.
#'
#' @param Table \code{data.frame}
#' @param FeatureNames \code{character vector} - Names of features to be crossed
#' @param RemoveNA \code{logical} - Indicating whether missing values should be removed prior to cross tabulation - Default: \code{FALSE}
#'
#' @return A \code{list} containing
#'            \itemize{ \item CrossTab (\code{data.frame})
#'                      \item ChiSq.PValue (\code{numeric}) }
#'
#' @export
#'
#' @author Bastian Reiter
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
GetCrossTab <- function(Table,
                        FeatureNames,
                        RemoveNA = FALSE)
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
{
  # --- For Testing Purposes ---
  # Table <- AugmentationOutput$AugmentedDataSet$Patient
  # FeaturesNames.S <- c("Sex", "CountDiagnoses")

  # --- Argument Validation ---
  assert_that(is.data.frame(Table),
              is.string(FeatureNames),
              is.logical(RemoveNA))

#-------------------------------------------------------------------------------

  # Get fixed Freda privacy settings
  PrivacyProfile <- dsFreda::Set.PrivacyProfile.Chosen
  PrivacySettings <- dsFreda::Set.PrivacyProfiles[[PrivacyProfile]]

  # If 'PrivacyProfile' is 'Development' lower NThreshold to -1 which effectively prevents subsequent masking
  if (PrivacyProfile == "Development") { PrivacySettings$NThreshold <- -1 }

  # Check if features are part of 'Table' and if they have a suitable class
  for (featurename in FeatureNames)
  {
      assert_that(featurename %in% names(Table),
                  msg = paste0("'", featurename, "' is not a valid feature name in '", TableName.S, "'."))
      assert_that(class(Table[[featurename]]) %in% c("character", "logical", "factor"),
                  msg = paste0("The specified feature '", featurename, "' is of class '", class(Table[[featurename]]), "' and therefore not suitable."))
  }

  # Depending on argument 'RemoveNA' define option that will control removal of NAs in cross tabulation
  OptionUseNA <- "ifany"
  if (RemoveNA == TRUE) { OptionUseNA <- "no" }

#-------------------------------------------------------------------------------

  # Get cross tab with joint counts
  CrossTab <- do.call(table, c(Table[FeatureNames], list(useNA = OptionUseNA))) %>%
                  as.data.frame() %>%
                  rename(JointCount = "Freq")

  # Calculate marginal counts and add them to 'CrossTab'
  for (featurename in FeatureNames)
  {
      MarginalCounts <- CrossTab %>%
                            group_by(across(all_of(featurename))) %>%
                                summarize(!!sym(paste0("MargCount.", featurename)) := sum(JointCount, na.rm = TRUE)) %>%
                            ungroup()

      CrossTab <- CrossTab %>%
                      left_join(MarginalCounts,
                                by = join_by(!!sym(featurename)))
  }


  # Mask all Counts that are below 'PrivacySettings$NThreshold'
  CrossTab <- CrossTab %>%
                  mutate(across(c("JointCount", starts_with("MargCount.")),
                                ~ case_when(.x <= PrivacySettings$NThreshold ~ TRUE,
                                            .default = FALSE),
                                .names = "IsMasked.{.col}")) %>%
                  mutate(across(c("JointCount", starts_with("MargCount.")),
                                ~ case_when(.x <= PrivacySettings$NThreshold ~ NA,
                                            .default = .x)))


  # Add relative frequencies (including marginal frequencies)
  # CrossTab <- CrossTab %>%
  #                 mutate(JointRelFreq = JointCount / sum(JointCount, na.rm = TRUE), .after = JointCount) %>%
  #                 mutate(across(starts_with("MargCount."),
  #                               ~ .x / sum(JointCount, na.rm = TRUE),
  #                               .names = "MargRelFreq.{.col}")) %>%
  #                 rename_with(.cols = starts_with("MargRelFreq.MargCount."),
  #                             .fn = ~ str_remove(.x, "MargCount."))


  # Perform Chi-Squared-Test and retrieve p-value
  ChiSq.PValue <- do.call(table, c(Table[FeatureNames])) %>%      # The cross tab used for test ignores NA values
                      as.matrix(.) %>%
                      chisq.test(x = .) %>%
                      pluck("p.value")


#-------------------------------------------------------------------------------
  if (PrivacyProfile %in% c("Development", "Loose"))
  {
      # Return list with CrossTab and ChiSq.PValue
      return(list(CrossTab = as.data.frame(CrossTab),
                  ChiSq.PValue = ChiSq.PValue))
  } else {
      # !!! TO DO: Implement cases for other Disclosure profiles
      return(list(ChiSq.PValue = ChiSq.PValue))
  }
}
