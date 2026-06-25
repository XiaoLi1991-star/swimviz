read_swim_table <- function(x, name) {
  if (is.null(x) || is.data.frame(x)) {
    return(x)
  }
  if (!is.character(x) || length(x) != 1L || is.na(x) || !nzchar(x)) {
    stop_bad_arg(name, "must be a data frame, a table file path, or NULL.")
  }
  if (!file.exists(x)) {
    stop_bad_arg(name, sprintf("file does not exist: %s", x))
  }

  ext <- tolower(tools::file_ext(x))
  if (ext %in% c("csv")) {
    return(utils::read.csv(x, stringsAsFactors = FALSE, check.names = FALSE))
  }
  if (ext %in% c("tsv", "tab", "txt")) {
    return(utils::read.delim(x, stringsAsFactors = FALSE, check.names = FALSE))
  }
  stop_bad_arg(name, "must be a .csv, .tsv, .tab, or .txt table file.")
}
