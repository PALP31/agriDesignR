#' Durum Wheat Split-Plot Heat Stress Dataset
#'
#' A simulated split-plot experiment evaluating the response of 5 durum wheat genotypes
#' (\code{G1} to \code{G5}) to high temperature stress (\code{Control_22C} vs. \code{Heat_36C})
#' across 4 randomized blocks.
#'
#' \itemize{
#'   \item \code{block}: Blocking factor (B1 to B4).
#'   \item \code{temperature}: Whole-plot factor (Control_22C, Heat_36C).
#'   \item \code{genotype}: Sub-plot factor (G1 to G5).
#'   \item \code{grain_yield}: Grain yield per plant (g).
#'   \item \code{spad}: Relative chlorophyll content (SPAD index).
#' }
#'
#' @docType data
#' @name wheat_splitplot
#' @usage data(wheat_splitplot)
#' @format A data frame with 40 rows and 5 variables.
#' @keywords datasets
"wheat_splitplot"

#' Tomato Nitrogen Fertilization RCBD Dataset
#'
#' A randomized complete block design (RCBD / DBCA) testing 4 nitrogen fertilizer
#' levels with 5 field blocks, containing intentional missing units for unbalance testing.
#'
#' \itemize{
#'   \item \code{block}: Field block (Block_1 to Block_5).
#'   \item \code{treatment}: Nitrogen level (N0_Control, N50, N100, N150).
#'   \item \code{fruit_weight}: Commercial fruit yield per plot (kg).
#'   \item \code{plant_density}: Count of established plants per plot (covariate).
#' }
#'
#' @docType data
#' @name tomato_rcbd
#' @usage data(tomato_rcbd)
#' @format A data frame with 20 rows and 4 variables.
#' @keywords datasets
"tomato_rcbd"

#' Maize Repeated Measures Drought Experiment
#'
#' Longitudinal dataset tracking maize biomass accumulation across 5 consecutive weeks
#' under 3 irrigation regimes across 12 individual pots.
#'
#' \itemize{
#'   \item \code{pot}: Experimental unit identifier (Pot_01 to Pot_12).
#'   \item \code{irrigation}: Watering regime (Well_Watered, Mild_Drought, Severe_Drought).
#'   \item \code{week}: Time of evaluation (W1 to W5).
#'   \item \code{biomass}: Aboveground dry biomass (g).
#' }
#'
#' @docType data
#' @name maize_repeated
#' @usage data(maize_repeated)
#' @format A data frame with 60 rows and 4 variables.
#' @keywords datasets
"maize_repeated"

#' Fungicide Dose-Response Spore Count CRD Dataset
#'
#' A completely randomized design (CRD / DCA) evaluating fungal spore germination
#' counts across 6 fungicide doses with 6 replications.
#'
#' \itemize{
#'   \item \code{dose}: Fungicide concentration (Dose_0 to Dose_5).
#'   \item \code{rep}: Replicate index (1 to 6).
#'   \item \code{spore_count}: Observed viable spore count (discrete count).
#' }
#'
#' @docType data
#' @name fungicide_crd
#' @usage data(fungicide_crd)
#' @format A data frame with 36 rows and 3 variables.
#' @keywords datasets
"fungicide_crd"

#' 3-Way Factorial Trial in Maize (Temperature x Irrigation x Genotype)
#'
#' A simulated 3-way factorial greenhouse/field experiment evaluating the interactive
#' effects of heat stress, drought stress, and maize genotypes across 3 complete blocks.
#'
#' @format A data frame with 36 rows and 6 variables:
#' \describe{
#'   \item{genotype}{Maize inbred line (B73, Mo17, PH207).}
#'   \item{irrigation}{Water regime (Well_Watered, Drought).}
#'   \item{temperature}{Thermal regime (Control_24C, Heat_38C).}
#'   \item{block}{Greenhouse block / bench (Block_1, Block_2, Block_3).}
#'   \item{biomass}{Shoot dry biomass (g).}
#'   \item{spad_chlorophyll}{SPAD chlorophyll index.}
#' }
#' @source Simulated agronomic trial in \code{agriDesignR}.
#' @usage data(maize_3way_factorial)
"maize_3way_factorial"
