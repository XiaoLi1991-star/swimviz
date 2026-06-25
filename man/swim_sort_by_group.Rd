% Generated manually from R/sort.R
\name{swim_sort_by_group}
\alias{swim_sort_by_group}
\title{Sort swimmer lanes by group}
\usage{
swim_sort_by_group(
  lanes,
  group = "Group",
  id = "id",
  start = "start",
  end = "end",
  group_order = NULL,
  within = c("duration", "id", "input"),
  decreasing = TRUE
)
}
\arguments{
\item{lanes}{A lane data frame or table file path.}
\item{group}{Group column name.}
\item{id}{Subject ID column name.}
\item{start, end}{Lane start/end column names, used when \code{within = "duration"}.}
\item{group_order}{Optional explicit order for groups.}
\item{within}{Within-group order: \code{"duration"}, \code{"id"}, or \code{"input"}.}
\item{decreasing}{Sort duration in decreasing order when \code{within = "duration"}.}
}
\value{
A data frame with rows sorted by group.
}
\description{
Reorders a lane table so patients are grouped together by a group column. Within each group, rows can be ordered by duration, ID, or kept in their current order. Use the returned lane table together with \code{preserve_order = TRUE} in \code{\link[=swim_plot_clinical]{swim_plot_clinical()}}.
}
