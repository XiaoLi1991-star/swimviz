% Generated manually from R/clinical-ledger.R
\name{swim_plot_clinical}
\alias{swim_plot_clinical}
\title{Draw a polished clinical swimmer plot}
\usage{
swim_plot_clinical(
  lanes,
  intervals,
  events = NULL,
  id = "id",
  start = "start",
  end = "end",
  group = "Group",
  group_title = NULL,
  ongoing = "ongoing",
  interval_start = "start",
  interval_end = "end",
  state = "state",
  event_time = "time",
  event = "event",
  event_label = "label",
  preserve_order = TRUE,
  show_legend = TRUE,
  style = c("publication", "editorial"),
  event_dodge_window = "auto",
  event_dodge_height = 0.22,
  time_unit = "months",
  x_label = NULL,
  title = NULL,
  subtitle = NULL,
  palette_response = NULL,
  palette_group = NULL,
  palette_event = NULL,
  base_size = 9.8
)
}
\arguments{
\item{lanes}{A lane data frame or table file path.}
\item{intervals}{A response-interval data frame or table file path.}
\item{events}{Optional event data frame or table file path.}
\item{id, start, end}{Column names for subject ID and lane start/end.}
\item{group}{Column name for treatment group.}
\item{group_title}{Optional group legend title. Defaults to \code{group}, so the displayed legend title follows the input table column name.}
\item{ongoing}{Optional column name indicating ongoing treatment.}
\item{interval_start, interval_end, state}{Column names for interval start/end and response state.}
\item{event_time, event, event_label}{Column names for event time, event type, and optional event label. Rows with \code{event_label == "Randomization"} are hidden by default.}
\item{preserve_order}{Preserve the input lane order. If \code{FALSE}, lanes are sorted by duration and ID.}
\item{show_legend}{Draw the right-side response, group, and event key.}
\item{style}{Visual style preset. \code{"publication"} is the stable default; \code{"editorial"} uses a lighter, more premium visual language.}
\item{event_dodge_window}{Time window for vertically dodging nearby events within the same patient. Use \code{"auto"} to estimate a visual window from the x-axis time span, or a non-negative number in data units.}
\item{event_dodge_height}{Vertical offset between dodged events.}
\item{time_unit}{Time unit shown in the x-axis title.}
\item{x_label}{Optional x-axis title. Defaults to \code{"Months on treatment"} when \code{time_unit = "months"}.}
\item{title, subtitle}{Optional plot title and subtitle. Defaults to no title for a compact panel figure.}
\item{palette_response, palette_group, palette_event}{Optional named palettes.}
\item{base_size}{Base text size.}
}
\value{
A ggplot object with \code{swimviz_params} containing auto layout and recommended export dimensions.
}
\description{
\code{swim_plot_clinical()} is a publication-oriented template for oncology-style swimmer plots. It expects three simple tables: subject lanes, response intervals, and optional point events. Layout spacing, legend reserve, event stacking, and recommended export dimensions are estimated from the data.
}
