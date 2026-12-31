# Read the Products from QuickBooks
readProducts <- \(filename = here::here("products.csv")) {
  # Read file
  products <- readr::read_csv(filename, show_col_types = FALSE)
  # Filter Fields
  products <- products |> dplyr::select(`Product/Service Name`, `Category`)
  return(products)
}

# Splits delimited items into separate rows and by amount and item
splitItems <- \(item) {
  # Select only the items, split at delimiter, and match amount and item
  item <- item |> stringr::str_split(";")
  item <- item |> unlist()
  item <- item |> stringr::str_match_all(stringr::regex("([0-9]{1,}) × (.*)"))
  # Most likely a slowish approach
  t_amount <- character(length(item))
  t_produt <- character(length(item))
  for(ind_item in seq_along(item)) {
    cur_item <- item[[ind_item]]
    t_amount[ind_item] <- cur_item[2]
    t_produt[ind_item] <- stringr::str_trim(cur_item[3])
  }
  # Removes bad characters from product names
  item <- tibble::tibble(amount = as.integer(t_amount),
                         product = removeQBCharacters(t_produt))
  return(item)
}

# Creates a data frame of products associated with an invoice
getProducts <- \(invoices) {
  # Select needed fields
  items <- invoices |> dplyr::select(`Order Number`, `Items`)
  # Remove meaningless data
  # Contemplated moving this into splitItems, but it added ~22 to microbenchmark
  items <- items |> dplyr::mutate(
    `Items` = stringr::str_remove_all(
      `Items`, stringr::regex("- Most Popular {0,1}|\\(.*:.*\\)")))
  separated <- list()
  # Could be slow but microbenchmark is often smaller than it can measure often
  for(ind in 1:nrow(items)) {
    # Add to temporary list
    separated[[ind]] <- splitItems(items[ind, 2])
  }
  # Replace the items character with the list
  items[[2]] <- separated
  return(items)
}

# Gets Products that need to be created
getNewProducts <- \(items, products, dummy_product = "MyCustomBakes Sale") {
  items <- do.call(rbind, items)
  items <- c(dummy_product, items[[2]]) |> unique() |> setdiff(products$`Product/Service Name`)
  return(items)
}

# Create Products
createProducts <- \(products,
                    category = "Cookie",
                    type = "Non-Inventory", #Service,
                    account = "Cookie Sales",
                    include_description = TRUE,
                    output_file = here::here("3_new_products.csv")) {
  new_products <- tibble::tibble(
    `Product/Service name` = products,
    `Category` = category,
    `Item type` = type,
    `Income account` = account,
    `Sales description` = ifelse(include_description,
                                 "Generated from MyCustomBakes",
                                 NULL))
  readr::write_csv(new_products, output_file)
  return(invisible(new_products))
}

# Create rename df
renameProducts <- \(products, new_products) {
  rename_df <- rbind(
    products,
    new_products |>
      dplyr::rename(`Product/Service Name` = `Product/Service name`) |>
      dplyr::select(`Product/Service Name`, `Category`)) |>
    dplyr::mutate(
      `New Name` =
        ifelse(is.na(`Category`) | `Category` == "",
               `Product/Service Name`,
               glue::glue("{`Category`}:{`Product/Service Name`}"))) |>
    dplyr::select(`New Name`, `Product/Service Name`)
  return(rename_df)
}
