# Explicit namespace imports.
#
# The package calls these through `pkg::fun`, but R CMD check's dependency
# scanner does not credit that usage for them, so declare them here.
#' @importFrom R6 R6Class
#' @importFrom readxl read_excel
#' @importFrom tools file_ext
#' @importFrom ggplot2 .data
NULL

# ggplot2 non-standard-evaluation column names.
#
# These are referenced through aes() inside plot helpers, so R CMD check
# cannot see the binding; declaring them here silences the false positive.
utils::globalVariables(c(
  "day",
  "label",
  "label_day",
  "survival",
  "survival_day",
  "treatment"
))
