#' Example subject lanes for swimmer plots
#'
#' A lightweight oncology-style subject timeline data set derived from
#' `pharmaverseadam` 1.3.0 test data.
#'
#' @format A data frame with 24 rows and 8 columns:
#' \describe{
#'   \item{id}{Compact patient identifier, such as P01.}
#'   \item{start}{Lane start time in months.}
#'   \item{end}{Lane end time in months.}
#'   \item{Group}{Planned treatment group.}
#'   \item{ongoing}{Logical flag for ongoing/censored follow-up.}
#'   \item{sex}{Subject sex.}
#'   \item{age_group}{Age group.}
#'   \item{site}{Site identifier.}
#' }
#' @source Derived from `pharmaverseadam` oncology test data
#'   (`adsl`, `adrs_onco`, `adtte_onco`), version 1.3.0.
#'   Source license: Apache License (>= 2).
"example_lanes"

#' Example response intervals for swimmer plots
#'
#' Tumor response intervals derived from `adrs_onco` records where
#' `PARAMCD == "OVR"`.
#'
#' @format A data frame with 22 rows and 4 columns:
#' \describe{
#'   \item{id}{Compact patient identifier, such as P01.}
#'   \item{start}{Interval start time in months.}
#'   \item{end}{Interval end time in months.}
#'   \item{state}{Response state, such as CR, PR, SD, PD, NE, or NC.}
#' }
#' @source Derived from `pharmaverseadam` oncology test data
#'   (`adrs_onco`), version 1.3.0. Source license:
#'   Apache License (>= 2).
"example_intervals"

#' Example events for swimmer plots
#'
#' Point events derived from response and time-to-event oncology data.
#'
#' @format A data frame with 31 rows and 5 columns:
#' \describe{
#'   \item{id}{Compact patient identifier, such as P01.}
#'   \item{time}{Event time in months.}
#'   \item{event}{Event type, such as First response, Progression, Death, or Censored.}
#'   \item{event_group}{Event subgroup used for labeling or styling.}
#'   \item{label}{Human-readable event label.}
#' }
#' @source Derived from `pharmaverseadam` oncology test data
#'   (`adrs_onco`, `adtte_onco`), version 1.3.0. Source license:
#'   Apache License (>= 2).
"example_events"

#' Example subject annotations for swimmer plots
#'
#' Subject-level annotation fields aligned with `example_lanes`.
#'
#' @format A data frame with 24 rows and 5 columns:
#' \describe{
#'   \item{id}{Compact patient identifier, such as P01.}
#'   \item{Group}{Planned treatment group.}
#'   \item{sex}{Subject sex.}
#'   \item{age_group}{Age group.}
#'   \item{site}{Site identifier.}
#' }
#' @source Derived from `pharmaverseadam` oncology test data
#'   (`adsl`), version 1.3.0. Source license:
#'   Apache License (>= 2).
"example_annotations"
