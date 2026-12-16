#' Hex code of a Toggl project color
#'
#' The API v9 takes the color of a project as a hex code. The API v8 took the
#' index of a color of the Toggl palette, and code written for it still
#' passes one: such an index is converted here instead of being ignored.
#'
#' @param color a hex code (`"#d94182"`), an index from 0 to 14 of the Toggl
#'   palette (`2`, or `"2"`), or `NULL`
#'
#' @return the hex code, or `NULL` when `color` is `NULL`
#' @export
#' @examples
#' toggl_color(0)
#' toggl_color(2)
#' toggl_color("#06aaf5")
toggl_color <- function(color) {
  if (is.null(color)) {
    return(NULL)
  }
  palette <- c("#0b83d9", "#9e5bd9", "#d94182", "#e36a00", "#bf7000",
               "#2da608", "#06a893", "#c9806b", "#465bb3", "#990099",
               "#c7af14", "#566614", "#d92b2b", "#525266", "#991102")
  if (length(color) != 1 || is.na(color)) {
    stop("`color` must be a single hex code or palette index, not ",
         deparse(color), call. = FALSE)
  }
  if (!is.character(color) && !is.numeric(color)) {
    stop("`color` must be a hex code or a palette index, not a ",
         class(color)[1], call. = FALSE)
  }
  if (is.character(color) && grepl("^#[0-9a-fA-F]{6}$", x = color)) {
    return(tolower(color))
  }
  index <- suppressWarnings(as.numeric(color))
  if (is.na(index) || index != round(index) || index < 0 || index >= length(palette)) {
    stop("`color` must be a hex code such as \"#06aaf5\" or a palette index from 0 to ",
         length(palette) - 1, ", not ", deparse(color), call. = FALSE)
  }
  palette[index + 1]
}
