# swimviz

`swimviz` is an R package for publication-ready swimmer plots from simple
clinical timeline tables.

The plotting system is built on `ggplot2`, and returned plots are regular
ggplot objects that can be further customized with ggplot2 layers.

The package is developed as a standalone R package first, with a clean API that
can later be wrapped by BioAgentsAI or other agent-driven plotting systems.

![Publication swimmer plot](man/figures/swimviz-publication.png)

## Highlights

- Table-first input: use data frames or `.csv`, `.tsv`, `.tab`, and `.txt`
  files.
- Polished clinical template: treatment exposure, response intervals, clinical
  events, group marks, ongoing arrows, and right-side legends.
- Two visual styles: `publication` for stable journal figures and `editorial`
  for a lighter premium look.
- Automatic layout: legend reserve, x-axis span, event dodging, and recommended
  export dimensions are estimated from the data.
- Clean response-state boundary: response states are read from `intervals`, and
  point events are read from `events`; no subject-level best-response table is
  required.
- Generic lower-level API: `swim_plot()`, `swim_spec()`, `swim_data()`, and
  validation helpers remain available for custom workflows.

## Try Online

You can try the plotting workflow on BioAgentsAI:
[https://bioagentsai.xyz/public/plots](https://bioagentsai.xyz/public/plots)

## Installation

Install from a local checkout during development:

```r
remotes::install_local("path/to/swimviz")
```

Or load directly from the package directory:

```r
devtools::load_all("path/to/swimviz")
```

## Clinical Template

The recommended entry point for oncology-style swimmer plots is
`swim_plot_clinical()`.

```r
library(swimviz)

p <- swim_plot_clinical(
  lanes = example_lanes,
  intervals = example_intervals,
  events = example_events
)

p
save_swim(p, "swimmer-publication.png")
```

Customize the x-axis title with `x_label`:

```r
swim_plot_clinical(
  lanes = example_lanes,
  intervals = example_intervals,
  events = example_events,
  x_label = "Time from treatment initiation (months)"
)
```

Use the lighter second template with `style = "editorial"`:

```r
p2 <- swim_plot_clinical(
  lanes = example_lanes,
  intervals = example_intervals,
  events = example_events,
  style = "editorial"
)

save_swim(p2, "swimmer-editorial.png")
```

![Editorial swimmer plot](man/figures/swimviz-editorial.png)

## Table File Input

The clinical template expects three simple tables.

`lanes.csv`:

```text
id,start,end,Group,ongoing,sex,age_group,site
P01,0,6,Placebo,TRUE,F,18-64,701
P02,0,5.9,High,FALSE,M,>64,701
```

`intervals.csv`:

```text
id,start,end,state
P01,0.7,1.9,SD
P01,1.9,2.1,NE
P01,2.1,6,CR
```

`events.csv`:

```text
id,time,event,event_group,label
P01,2.1,First response,CR,First CR
P02,6,Censored,Censored,Last Tumor Assessment
```

The bundled example tables are derived from the openly licensed
`pharmaverseadam` oncology test datasets:

- `adsl`: subject-level treatment dates, treatment arm, sex, age group, and
  site.
- `adrs_onco`: oncology response records used to build response intervals.
- `adtte_onco`: time-to-event records used to derive progression, death, and
  censoring events.

The example table values are intentionally used as display labels. `swimviz`
does not internally translate treatment groups, response states, or event
names.

Common response-state labels in the example:

- `CR`: complete response.
- `PR`: partial response.
- `SD`: stable disease.
- `PD`: progressive disease.
- `NE`: not evaluable.
- `NC`: non-CR/non-PD, shown as a compact label in the example data.

Common event labels in the example:

- `First response`: first observed `CR` or `PR` response.
- `Progression`: disease progression event.
- `Death`: death event.
- `Censored`: censored follow-up or last tumor assessment.

Installed example CSVs are available through `system.file()`:

```r
lanes_file <- system.file("extdata", "lanes.csv", package = "swimviz")
intervals_file <- system.file("extdata", "intervals.csv", package = "swimviz")
events_file <- system.file("extdata", "events.csv", package = "swimviz")

p <- swim_plot_clinical(
  lanes = lanes_file,
  intervals = intervals_file,
  events = events_file,
  group = "Group",
  time_unit = "months"
)

save_swim(p, "swimmer-from-csv.pdf")
```

If your table names differ, pass the column names explicitly:

```r
swim_plot_clinical(
  lanes = "subjects.csv",
  intervals = "responses.csv",
  events = "events.csv",
  id = "patient_id",
  start = "start_month",
  end = "end_month",
  group = "Treatment",
  interval_start = "response_start",
  interval_end = "response_end",
  state = "response_state",
  event_time = "event_month"
)
```

## Sorting Patients

Use `swim_sort_by_group()` to group patients before plotting.

```r
lanes_sorted <- swim_sort_by_group(
  example_lanes,
  group = "Group",
  group_order = c("Placebo", "High", "Low")
)

swim_plot_clinical(
  lanes_sorted,
  example_intervals,
  example_events,
  preserve_order = TRUE
)
```

## Export

`save_swim()` uses the recommended dimensions attached by
`swim_plot_clinical()` when `width = "auto"` and `height = "auto"`.

```r
p <- swim_plot_clinical(example_lanes, example_intervals, example_events)
save_swim(p, "figure.png", width = "auto", height = "auto", dpi = 450)
```

## Lower-Level API

For custom swimmer plots, use:

- `swim_plot()` for general swimmer plots from data frames or table paths.
- `swim_spec()` for patchable plot specifications.
- `swim_data()` and `swim_mapping()` for explicit data/mapping objects.
- `inspect_swim_plot()` for layout diagnostics and export suggestions.
- `swim_validate()`, `swim_inspect()`, and `swim_suggest()` for lower-level
  validation and tuning.

## Data Boundary

`swimviz` is a plotting package. It does not calculate response states,
progression events, survival endpoints, or clinical classifications. These
analysis decisions should already be present in the input tables.

The bundled example data are derived from openly licensed `pharmaverseadam`
oncology test data. The default clinical template does not require a
subject-level best-response table or column.

## License

MIT.
