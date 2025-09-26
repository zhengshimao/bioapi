#' Extract form field information from a web page
#'
#' This function retrieves all HTML form fields from a given web page URL.
#' It is useful for identifying the correct field names, types, and default values
#' when you want to programmatically submit data to a web form (e.g., with \pkg{httr}).
#'
#' @param url A character string. The URL of the web page that contains the form.
#'
#' @return A data frame with the following columns:
#' \describe{
#'   \item{form_id}{The index of the form on the page (useful if multiple forms exist).}
#'   \item{field}{The field name (to be used in POST body).}
#'   \item{type}{The input type (e.g., textarea, select, input, checkbox).}
#'   \item{value}{The default value of the field, if any.}
#' }
#'
#' @examples
#' \dontrun{
#' url <- "https://ddg-pharmfac.net/vaxijen/VaxiJen/VaxiJen.html"
#' fields <- get_form_fields(url)
#' print(fields)
#' }
#'
#' @export
get_form_fields <- function(url) {
  pg <- rvest::read_html(url)
  forms <- rvest::html_form(pg)
  if (length(forms) == 0) {
    stop("该页面没有发现 form 表单。")
  }

  # 提取所有表单的字段信息
  info <- lapply(seq_along(forms), function(i) {
    f <- forms[[i]]
    tibble::tibble(
      form_id   = i,
      field     = names(f$fields),
      type      = vapply(f$fields, function(x) x$type, character(1)),
      value     = vapply(f$fields, function(x) as.character(x$value %||% ""), character(1))
    )
  })

  do.call(rbind, info)
}


