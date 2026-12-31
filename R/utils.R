# Remove characters QuickBooks doesn't like
removeQBCharacters <- \(raw) {
  raw <- raw |>
    stringr::str_replace_all(r"(["\\:/<>|\[\]{}&#%@*;',])", "")
  return(raw)
}
