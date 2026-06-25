#' Sort swimmer lanes by group
#'
#' Reorders a lane table so patients are grouped together by a group column.
#' Within each group, rows can be ordered by duration, ID, or kept in their
#' current order. Use the returned lane table together with
#' `preserve_order = TRUE` in [swim_plot_clinical()].
#'
#' @param lanes A lane data frame or table file path.
#' @param group Group column name.
#' @param id Subject ID column name.
#' @param start,end Lane start/end column names, used when `within = "duration"`.
#' @param group_order Optional explicit order for groups.
#' @param within Within-group order: `"duration"`, `"id"`, or `"input"`.
#' @param decreasing Sort duration in decreasing order when
#'   `within = "duration"`.
#'
#' @return A data frame with rows sorted by group.
#' @export
swim_sort_by_group <- function(lanes,
                               group = "Group",
                               id = "id",
                               start = "start",
                               end = "end",
                               group_order = NULL,
                               within = c("duration", "id", "input"),
                               decreasing = TRUE) {
  within <- match.arg(within)
  check_string_arg(group, "group")
  check_string_arg(id, "id")
  check_string_arg(start, "start")
  check_string_arg(end, "end")

  lanes <- read_swim_table(lanes, "lanes")
  require_table_columns(lanes, c(id, group), "lanes")
  if (within == "duration") {
    require_table_columns(lanes, c(start, end), "lanes")
  }

  group_values <- as.character(lanes[[group]])
  if (is.null(group_order)) {
    group_order <- unique(group_values)
  } else {
    group_order <- as.character(group_order)
  }
  group_rank <- match(group_values, group_order)
  group_rank[is.na(group_rank)] <- length(group_order) + match(group_values[is.na(group_rank)], unique(group_values[is.na(group_rank)]))

  input_rank <- seq_len(nrow(lanes))
  if (within == "duration") {
    duration <- as.numeric(lanes[[end]]) - as.numeric(lanes[[start]])
    duration_key <- if (isTRUE(decreasing)) -duration else duration
    order_index <- order(group_rank, duration_key, as.character(lanes[[id]]), input_rank, na.last = TRUE)
  } else if (within == "id") {
    order_index <- order(group_rank, as.character(lanes[[id]]), input_rank, na.last = TRUE)
  } else {
    order_index <- order(group_rank, input_rank, na.last = TRUE)
  }

  lanes[order_index, , drop = FALSE]
}
