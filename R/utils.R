#' Remove characters QuickBooks doesn't like
#'
#' @param raw A vector of characters
#'
#' @returns
#' A vector of characters with problematic characters removed
#'
#' @examples
#' \dontrun{product_names <- removeQBCharacters(product_names)}
#'
#' @importFrom  stringr str_replace_all
#'
#' @export
removeQBCharacters <- \(raw) {
  raw <- raw |>
    stringr::str_replace_all(r"(["\\:/<>|\[\]{}&#%@*;',])", "")
  return(raw)
}
