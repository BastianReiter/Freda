

library(dplyr)
library(usethis)


#===============================================================================
# FREDA Module Template
#===============================================================================

FREDAModule.Template <- MakeFREDAModule(ModuleIdentifier = "Template",
                                        ExcelFilePath = file.path("C:", "ARBEIT Lokal", "dsCCPhos", "Development", "Data", "ModuleData", "FREDAModule_CCP.xlsx"))

# Save data in .rda-file and make it part of package
usethis::use_data(FREDAModule.Template, overwrite = TRUE)



#===============================================================================
# Freda Alpha Palettes
#===============================================================================

FredaAlphaPalettes <- list(Levels_2 = c(0.5, 0.9),
                           Levels_3 = c(0.2, 0.5, 0.9),
                           Levels_4 = c(0.3, 0.5, 0.7, 0.9),
                           Levels_5 = c(0.4, 0.5, 0.6, 0.7, 0.8))

# Save data in .rda-file and make it part of package
use_data(FredaAlphaPalettes, overwrite = TRUE)


#===============================================================================
# Freda Colors
#===============================================================================

FredaColors <- list(LightGrey = "#EDEDED",
                    MediumGrey = "#D0D0D0",
                    DarkGrey = "#595959",
                    #---------
                    Primary = "#054996",
                    PrimaryLight = "#05499650",
                    Secondary = "#8e1e39",
                    SecondaryLight = "#8e1e3950",
                    Tertiary = "#2B8C88",
                    TertiaryLight = "#2B8C8850",
                    #---------
                    Accent = "#960551",
                    AccentLight = "#96055150",
                    #---------
                    BlueNice = "#7EA6E0",
                    Green = "#269D27",
                    Orange = "#DE8F02",
                    Red = "#A90939")

# Save data in .rda-file and make it part of package
use_data(FredaColors, overwrite = TRUE)


#===============================================================================
# Privacy Settings
#===============================================================================

MakePrivacyProfile <- function(NThreshold = 5,
                               FilterTable.MinN = 5,
                               GetFrequencyTable.Threshold.ProportionUniqueValuesToRows = NA,
                               GetReportingObject.AllowedObjectNames = NULL,
                               GetTestData.Enable = FALSE,
                               GetTestData.MaxSampleSize = NA,
                               GetTestData.Mode = NA)
{
    list(NThreshold = NThreshold,
         FilterTable.MinN = FilterTable.MinN,
         GetFrequencyTable.Threshold.ProportionUniqueValuesToRows = GetFrequencyTable.Threshold.ProportionUniqueValuesToRows,
         GetReportingObject.AllowedObjectNames = GetReportingObject.AllowedObjectNames,
         GetTestData.Enable = GetTestData.Enable,
         GetTestData.MaxSampleSize = GetTestData.MaxSampleSize,
         GetTestData.Mode = GetTestData.Mode)
}

Set.PrivacyProfiles <- list("Development" = MakePrivacyProfile(NThreshold = NA,
                                                               FilterTable.MinN = NA,
                                                               GetFrequencyTable.Threshold.ProportionUniqueValuesToRows = NA,
                                                               GetReportingObject.AllowedObjectNames = NULL,
                                                               GetTestData.Enable = TRUE,
                                                               GetTestData.MaxSampleSize = NA,
                                                               GetTestData.Mode = "ColumnsConnected"),
                            "Loose" = MakePrivacyProfile(NThreshold = 10,
                                                         FilterTable.MinN = 5,
                                                         GetFrequencyTable.Threshold.ProportionUniqueValuesToRows = 0.05,
                                                         GetReportingObject.AllowedObjectNames = NULL,
                                                         GetTestData.Enable = TRUE,
                                                         GetTestData.MaxSampleSize = 10,
                                                         GetTestData.Mode = "ColumnsDisconnected"),
                            "Strict" = MakePrivacyProfile(NThreshold = 5,
                                                          FilterTable.MinN = 5,
                                                          GetFrequencyTable.Threshold.ProportionUniqueValuesToRows = 0.1,
                                                          GetReportingObject.AllowedObjectNames = NULL,
                                                          GetTestData.Enable = FALSE,
                                                          GetTestData.MaxSampleSize = NA,
                                                          GetTestData.Mode = NA))

# Save data in .rda-file and make it part of package
usethis::use_data(Set.PrivacyProfiles, overwrite = TRUE)

Set.PrivacyProfile.Chosen <- "Loose"
usethis::use_data(Set.PrivacyProfile.Chosen, overwrite = TRUE)


