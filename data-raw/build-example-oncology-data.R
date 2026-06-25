# Derive lightweight swimviz example data from pharmaverseadam oncology data.
#
# Source package: pharmaverseadam 1.3.0
# Source license: Apache License (>= 2)

if (!requireNamespace("pharmaverseadam", quietly = TRUE)) {
  stop(
    "Package `pharmaverseadam` is required to rebuild example data. ",
    "Install it with install.packages('pharmaverseadam').",
    call. = FALSE
  )
}

data("adsl", package = "pharmaverseadam")
data("adrs_onco", package = "pharmaverseadam")
data("adtte_onco", package = "pharmaverseadam")

month_days <- 30.4375

treated <- adsl[!is.na(adsl$TRTSDT) & !is.na(adsl$TRTEDT) & adsl$ARM != "Screen Failure", ]
treated <- treated[order(treated$USUBJID), ]

ovr <- adrs_onco[adrs_onco$PARAMCD == "OVR" & !is.na(adrs_onco$AVALC), ]
event_tte <- adtte_onco[adtte_onco$PARAMCD %in% c("PFS", "OS") & adtte_onco$CNSR == 0, ]

priority_ids <- unique(c(ovr$USUBJID, event_tte$USUBJID))
priority_ids <- priority_ids[priority_ids %in% treated$USUBJID]
fill_ids <- treated$USUBJID[!treated$USUBJID %in% priority_ids]
selected_ids <- unique(c(priority_ids, fill_ids))
selected_ids <- selected_ids[seq_len(min(24L, length(selected_ids)))]

selected_adsl <- treated[match(selected_ids, treated$USUBJID), ]
selected_adsl$display_group <- selected_adsl$ARM
selected_adsl$display_group[selected_adsl$display_group == "Xanomeline High Dose"] <- "High"
selected_adsl$display_group[selected_adsl$display_group == "Xanomeline Low Dose"] <- "Low"

selected_tte <- adtte_onco[
  adtte_onco$USUBJID %in% selected_ids & adtte_onco$PARAMCD %in% c("PFS", "OS"),
]
pfs <- selected_tte[selected_tte$PARAMCD == "PFS", ]
os <- selected_tte[selected_tte$PARAMCD == "OS", ]

lane_end_days <- selected_adsl$TRTDURD
pfs_match <- match(selected_adsl$USUBJID, pfs$USUBJID)
pfs_days <- pfs$AVAL[pfs_match]
lane_end_days <- pmax(lane_end_days, pfs_days, na.rm = TRUE)
lane_end_days[!is.finite(lane_end_days)] <- selected_adsl$TRTDURD[!is.finite(lane_end_days)]

example_lanes <- data.frame(
  id = selected_adsl$USUBJID,
  start = 0,
  end = round(lane_end_days / month_days, 1),
  Group = selected_adsl$display_group,
  ongoing = FALSE,
  sex = selected_adsl$SEX,
  age_group = selected_adsl$AGEGR1,
  site = selected_adsl$SITEID,
  stringsAsFactors = FALSE
)

pfs_censor <- pfs[pfs$CNSR == 1, ]
example_lanes$ongoing <- example_lanes$id %in% pfs_censor$USUBJID

id_map <- stats::setNames(sprintf("P%02d", seq_len(nrow(example_lanes))), example_lanes$id)

selected_ovr <- ovr[ovr$USUBJID %in% selected_ids, ]
selected_ovr$time <- as.numeric(selected_ovr$ADT - selected_adsl$TRTSDT[match(selected_ovr$USUBJID, selected_adsl$USUBJID)]) / month_days
selected_ovr <- selected_ovr[is.finite(selected_ovr$time), ]
selected_ovr <- selected_ovr[order(selected_ovr$USUBJID, selected_ovr$time), ]
selected_ovr$display_state <- selected_ovr$AVALC
selected_ovr$display_state[selected_ovr$display_state == "NON-CR/NON-PD"] <- "NC"

interval_rows <- list()
if (nrow(selected_ovr) > 0L) {
  split_ovr <- split(selected_ovr, selected_ovr$USUBJID)
  interval_rows <- lapply(split_ovr, function(subject_rows) {
    lane_end <- example_lanes$end[match(subject_rows$USUBJID[1], example_lanes$id)]
    starts <- pmax(0, round(subject_rows$time, 1))
    ends <- c(starts[-1], lane_end)
    data.frame(
      id = subject_rows$USUBJID,
      start = starts,
      end = pmax(starts, round(ends, 1)),
      state = subject_rows$display_state,
      stringsAsFactors = FALSE
    )
  })
}
example_intervals <- if (length(interval_rows) > 0L) {
  do.call(rbind, interval_rows)
} else {
  data.frame(id = character(), start = numeric(), end = numeric(), state = character())
}
row.names(example_intervals) <- NULL

response_events <- selected_ovr[selected_ovr$AVALC %in% c("CR", "PR"), ]
response_events <- response_events[!duplicated(response_events$USUBJID), ]
response_events <- data.frame(
  id = response_events$USUBJID,
  time = round(response_events$time, 1),
  event = "First response",
  event_group = response_events$AVALC,
  label = paste("First", response_events$AVALC),
  stringsAsFactors = FALSE
)

progression_events <- pfs[pfs$USUBJID %in% selected_ids & pfs$CNSR == 0, ]
progression_events <- data.frame(
  id = progression_events$USUBJID,
  time = round(progression_events$AVAL / month_days, 1),
  event = "Progression",
  event_group = "Progression",
  label = progression_events$EVNTDESC,
  stringsAsFactors = FALSE
)

death_events <- os[os$USUBJID %in% selected_ids & os$CNSR == 0, ]
death_events <- data.frame(
  id = death_events$USUBJID,
  time = round(death_events$AVAL / month_days, 1),
  event = "Death",
  event_group = "Death",
  label = death_events$EVNTDESC,
  stringsAsFactors = FALSE
)

censor_events <- pfs[pfs$USUBJID %in% selected_ids & pfs$CNSR == 1, ]
censor_events <- censor_events[!duplicated(censor_events$USUBJID), ]
censor_events <- data.frame(
  id = censor_events$USUBJID,
  time = round(censor_events$AVAL / month_days, 1),
  event = "Censored",
  event_group = "Censored",
  label = censor_events$EVNTDESC,
  stringsAsFactors = FALSE
)

example_events <- rbind(response_events, progression_events, death_events, censor_events)
example_events <- example_events[example_events$id %in% example_lanes$id & is.finite(example_events$time), ]
example_events <- example_events[order(example_events$id, example_events$time, example_events$event), ]
row.names(example_events) <- NULL

example_annotations <- example_lanes[, c("id", "Group", "sex", "age_group", "site")]

example_lanes$id <- unname(id_map[example_lanes$id])
example_intervals$id <- unname(id_map[example_intervals$id])
example_events$id <- unname(id_map[example_events$id])
example_annotations$id <- unname(id_map[example_annotations$id])

dir.create("data", showWarnings = FALSE)
save(example_lanes, file = file.path("data", "example_lanes.rda"), compress = "xz")
save(example_intervals, file = file.path("data", "example_intervals.rda"), compress = "xz")
save(example_events, file = file.path("data", "example_events.rda"), compress = "xz")
save(example_annotations, file = file.path("data", "example_annotations.rda"), compress = "xz")

message("Saved swimviz example data: ",
        nrow(example_lanes), " lanes, ",
        nrow(example_intervals), " intervals, ",
        nrow(example_events), " events.")
