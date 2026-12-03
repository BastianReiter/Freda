
#' MakeFREDAModule
#'
#' `r lifecycle::badge("experimental")` \cr\cr
#'
#' Create a FREDA Module - a \code{list} object containing meta data for a specific data model and settings on how to refine data with FREDA functionality.
#'
#' @param ExcelFilePath \code{string} - Absolute file path to an excel file that contains meta data and settings data for a specific data model
#' @param AdditionalValueSets \code{list} - Containing additional vectors of eligible values not described in the excel file
#'
#' @return A \code{list} representing a FREDA module:
#'              \itemize{ \item Identifier \code{string}
#'                        \item MetaData \code{list}
#'                          \itemize{ \item Tables \code{data.frame}
#'                                    \item Features \code{data.frame}
#'                                    \item Values \code{data.frame}}
#'                        \item Settings \code{list}
#'                          \itemize{ \item RefinementProcess \code{data.frame}
#'                                    \item DataRemediation \code{list}
#'                                      \itemize{ \item Process \code{data.frame}
#'                                                \item TransformativeExpressions \code{data.frame}
#'                                                \item StringExtraction \code{data.frame}
#'                                                \item Dictionary \code{data.frame}
#'                                                \item FuzzyStringMatching \code{data.frame}}
#'                                    \item FeatureRequirements \code{data.frame}
#'                                    \item FeatureTracking \code{data.frame}
#'                                    \item PrimaryTableCleaning \code{data.frame}
#'                                    \item RecordSubsumption \code{data.frame}
#'                                    \item SecondaryTableCleaning \code{data.frame}
#'                                    \item TableNormalization \code{data.frame}}}
#'
#' @export
#'
#' @author Bastian Reiter
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
MakeFREDAModule <- function(ExcelFilePath,
                            AdditionalValueSets = NULL)
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
{
  # --- For Testing Purposes ---
  # ExcelFilePath <- file.path("C:", "ARBEIT Lokal", "dsCCPhos", "Development", "Data", "ModuleData", "FREDAModule_CCP.xlsx")
  # AdditionalValueSets <- list(OncotreeCode = list(Table = "Diagnosis",
  #                                                 FeatureName.Refined = "OncotreeCode",
  #                                                 Value.Source = AnnotationGx::getOncotreeTumorTypes()$code))

  # --- Argument Validation ---
  assert_that(is.string(ExcelFilePath))
  if (!is.null(AdditionalValueSets)) { assert_that(is.list(AdditionalValueSets)) }


#-------------------------------------------------------------------------------
# Read in Package Data from xlsx-file
#-------------------------------------------------------------------------------

  Sheetnames <- c("Meta.General",
                  "Meta.Tables",
                  "Meta.Features",
                  "Meta.Values",
                  "Proc.TableNormalization",
                  "Set.RefinementProcess",
                  "Set.PrimaryTableCleaning",
                  "Set.SecondaryTableCleaning",
                  "Set.RecordSubsumption",
                  "Set.FeatureRequirements",
                  "Set.FeatureTracking",
                  "Set.DataRemediation",
                  "Set.TransformativeExpressions",
                  "Set.StringExtraction",
                  "Set.Dictionary",
                  "Set.FuzzyStringMatching")

  for (sheetname in Sheetnames)
  {
      Table <- readxl::read_excel(path = ExcelFilePath,
                                  sheet = sheetname,
                                  skip = 2,
                                  col_types = "text")

      # In case of 'Meta.General' create a list
      if (sheetname == "Meta.General")
      {
          Meta.General <- set_names(Table$Value, Table$Parameter) %>%
                              as.list()

      # else create data.frames
      } else {

          ColumnTypes <- readxl::read_excel(path = ExcelFilePath,
                                            sheet = sheetname,
                                            range = readxl::cell_rows(2),
                                            col_names = colnames(Table)) %>%
                              tidyr::pivot_longer(everything(),
                                                  names_to = "Column",
                                                  values_to = "Type")

          if (nrow(ColumnTypes) > 0)
          {
              for (i in 1:nrow(ColumnTypes))
              {
                  Table <- Table %>%
                              mutate(across(all_of(ColumnTypes$Column[i]),
                                            ~ Freda::FormatData(.x, ColumnTypes$Type[i])))
              }
          }

          # Re-assign 'Table' in local environment with the value of 'sheetname'
          assign(x = sheetname,
                 value = Table)
      }
  }


#-------------------------------------------------------------------------------
# Integrate additional value sets not included in the excel file
#-------------------------------------------------------------------------------

  if (length(AdditionalValueSets) > 0)
  {
      Addition <- AdditionalValueSets %>%
                      map(\(List) tibble(Table = List$Table,
                                         FeatureName.Refined = List$FeatureName.Refined,
                                         Value.Source = List$Value.Source,
                                         Value.Refined = List$Value.Source)) %>%
                      list_rbind()

      Meta.Values <- Meta.Values %>%
                          bind_rows(Addition)
  }


#-------------------------------------------------------------------------------
  return(list(Identifier = Meta.General$Identifier,
              MetaData = list(Tables = Meta.Tables,
                              Features = Meta.Features,
                              Values = Meta.Values),
              Settings = list(RefinementProcess = Set.RefinementProcess,
                              DataRemediation = list(Process = Set.DataRemediation,
                                                     TransformativeExpressions = Set.TransformativeExpressions,
                                                     StringExtraction = Set.StringExtraction,
                                                     Dictionary = Set.Dictionary,
                                                     FuzzyStringMatching = Set.FuzzyStringMatching),
                              FeatureRequirements = Set.FeatureRequirements,
                              FeatureTracking = Set.FeatureTracking,
                              PrimaryTableCleaning = Set.PrimaryTableCleaning,
                              RecordSubsumption = Set.RecordSubsumption,
                              SecondaryTableCleaning = Set.SecondaryTableCleaning,
                              TableNormalization = Proc.TableNormalization)))
}
