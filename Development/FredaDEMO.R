

#===============================================================================
#
#   FREDA DEMO
#
#===============================================================================


library(Freda)
library(FredaGUI)


#===============================================================================
# Load CCP test data as Source Data Set
#===============================================================================

CCP.SourceDataSet <- readRDS("../Data/CCP/CCPTestData2026.rds")

CCP.FREDAModule <- MakeFREDAModule(ExcelFilePath = file.path("C:", "ARBEIT Lokal", "dsCCPhos", "Development", "Data", "ModuleData", "FREDAModule_CCP.xlsx"))


#===============================================================================
# Perform preparatory operations prior to refinement
#===============================================================================

SDSPreparation <- PrepareSourceData(SourceDataSet = CCP.SourceDataSet,
                                    FREDAModule = CCP.FREDAModule,
                                    Conversion.IntoCharacter = "All",
                                    #Conversion.DateIntoPOSIXct.S = .encode_tidy_eval("list('.All' = c('%Y%m%d%H%M', '%Y%m%d', '%Y-%m-%d'))", .get_encode_dictionary()),
                                    RecodeFeatureNames = TRUE)

# RawDataSet <- SDSPreparation$SourceDataSet



#===============================================================================
# Check Tables for existence and completeness
#===============================================================================

SDSCheck <- GetDataSetCheck(DataSet = CCP.SourceDataSet,
                            FREDAModule = CCP.FREDAModule,
                            Stage = "Source")


#===============================================================================
# Refine data
#===============================================================================

RefinementOutput <- RefineData(SourceDataSet = CCP.SourceDataSet,
                               FREDAModule = CCP.FREDAModule)


CCP.RefinedDataSet <- RefinementOutput$DataSet

RDSCheck <- GetDataSetCheck(DataSet = CCP.RefinedDataSet,
                            FREDAModule = CCP.FREDAModule,
                            Stage = "Refined")


#===============================================================================
# EXPLORATION
#===============================================================================

# Explore the reporting objects running Shiny apps from 'FredaGUI'
#-------------------------------------------------------------------------------
# For exploring Refinement results
Widget.RefinementReport(RefinementReport = AggregateRefinementReports(list(DEMO = RefinementOutput$Report)))
# For exploring Data Set Checks
Widget.DataSetCheck(SDSCheckData = AggregateDataSetChecks(list(DEMO = SDSCheck)),
                    RDSCheckData = AggregateDataSetChecks(list(DEMO = RDSCheck)))


