
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#
# --- DOCUMENTATION of Package Data ---
#
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~


#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# FREDAModule.Template.rda
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

#' FREDA Modules
#'
#' A FREDA Module is a \code{list} that contains meta data describing a specific data model,
#' as well as \code{data.frames} with data on dynamic processing settings used in \code{\link{Freda::RefineData}}.
#'
#' @format ## `FREDAModule.Template`
#' \code{list}
#' \describe{
#'      \item{ID}{\code{string} serving as an identifier for the FREDA Module}
#'      \item{MetaData}{\code{list} containing the following \code{data.frames}:
#'                          \item{Tables - A \code{data.frame} containing meta data about corresponding table names in Source Data Set (SDS) and Refined Data Set (RDS):
#'                              \describe{  \item{TableID}{}
#'                                          \item{TableName.Raw}{Table name in Raw Data Model}
#'                                          \item{TableName.Curated}{Corresponding table name in Curated Data Model}
#'                                          \item{Role}{Indicating role of table in the relational data set. Usually one of 'Seed' / 'Root' / 'Branch'}}}
#'                          \item{Features - A \code{data.frame} containing meta data about corresponding feature names in Source Data Set (SDS) and Refined Data Set (RDS):
#'                              \describe{  \item{FeatureID}{}
#'                                          \item{TableID}{}
#'                                          \item{TableName.Raw}{Name of table in Opal}
#'                                          \item{TableName.Curated}{Name of table after loading into R session}
#'                                          \item{FeaturePosition}{Position of Feature in Table}
#'                                          \item{FeatureName.Raw}{Feature name in Raw Data Model}
#'                                          \item{FeatureName.Curated}{Corresponding feature name in Curated Data Model}
#'                                          \item{IsPrimaryKey}{Indicating whether feature serves as primary key for corresponding table}
#'                                          \item{Type}{Data type}
#'                                          \item{Scale}{Scale of measure}
#'                                          \item{HasEligibleValueSet}{Indicating whether values of feature are part of a finite, discrete eligible value set}
#'                                          \item{Subsumption.IsDistinctive}{Indicating whether feature is used to strictly distinguish different records. Used in record subsumption.}
#'                                          \item{Subsumption.IsNegligible}{Indicating whether feature holds negligible information. Used in record subsumption.}}}
#'                          \item{Values - A \code{data.frame} containing meta data about data values in Source Data Set (SDS) and Refined Data Set (RDS):
#'                              \describe{  \item{FeatureID}{}
#'                                          \item{Table}{Table name}
#'                                          \item{Feature.Raw}{Raw feature name}
#'                                          \item{Feature.Curated}{Curated feature name}
#'                                          \item{ScaleLevel}{Scale level of feature}
#'                                          \item{Value.Raw}{Value in original / raw data}
#'                                          \item{Value.Curated}{Value as preferred}
#'                                          \item{Label.Curated}{Label for coded feature values}
#'                                          \item{Label.Raw}{Label in original data}
#'                                          \item{FactorRank}{Used to determine order in values}
#'                                          \item{ComparatorCode}{Assignment of numeric value to certain non-numeric values to enable comparison operations}}}}
#'      \item{Features}{\code{list} containing the following \code{data.frames}:
#'                          \item{RefinementProcess}}}
#' }
#' @source <https://github.com/BastianReiter/Freda/blob/main/Development/MetaData>
#' @author Bastian Reiter
"FREDAModule.Template"



#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# Set.PrivacyProfiles.rda
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

#' Different profiles of privacy settings used to determine disclosure control in relevant Freda functions
#'
#' @format ## `Set.PrivacyProfiles`
#' \code{list}
#' \describe{
#'    \item{Profile}{'Development' / 'Loose' or 'Strict'}
#'    \item{NThreshold}{The minimum sample size required for transmission of aggregated data to client}}
"Set.PrivacyProfiles"


#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# Set.PrivacyProfile.Chosen.rda
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

#' Chosen privacy profile
#'
#' @format ## `Set.PrivacyProfile.Chosen`
#' \code{string}
"Set.PrivacyProfile.Chosen"

