#' Read the Products from QuickBooks
#'
#' This should be export from QuickBooks > Sales & Get Paid > Products & Services
#'
#' @param filename A csv file consisting of at least the columns
#' `Product/Service Name` and `Category`, by default it will use
#' `products.csv` from your working directory
#'
#' @returns
#' A dataframe with `Product/Service Name` and `Category`
#'
#' @examples
#' \dontrun{customers <- readCustomers()}
#'
#' @importFrom  here here
#' @importFrom readr read_csv
#' @importFrom dplyr select
#'
#' @export
readProducts <- \(filename = here::here("products.csv")) {
  # Read file
  products <- readr::read_csv(filename, show_col_types = FALSE)
  # Filter Fields
  products <- products |> dplyr::select(`Product/Service Name`, `Category`)
  return(products)
}

#' Splits delimited purchases
#'
#' Splits delimited items into separate rows and by amount and item
#'
#' @param item A character of items deliminated with `;` and with the
#' amount and purchase separated with ` × `, note that is not a normal `x`
#' character
#'
#' @returns
#' A tibble with `amount` and `product`
#'
#' @examples
#' \dontrun{split_purchase <- splitItems(raw_purchase)}
#'
#' @importFrom stringr str_split str_match_all regex str_trim
#' @importFrom tibble tibble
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

#' Get products from invoices
#'
#' Creates a data frame of products associated with an invoice
#'
#' @param invoices a data frame from [processInvoices()]
#'
#' @returns A data frame with `Order Number` and `Items`.
#' The `Items` column consists of data frames containing the individual products
#' in each invoice.
#'
#' @examples
#' \dontrun{proc_products <- getProducts(invoices)}
#'
#' @export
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

#' Gets products that need to be created
#'
#' Gets new products that need to be imported into QuickBooks
#'
#' @param items A data frame from [getProducts()]
#' @param products A data frame from [readProducts()]
#' @param dummy_product A character for the name of your dummy product
#' that will contain the actual cost for the order
#' (Default: "MyCustomBakes Sale")
#'
#' @returns A vector of new product names that need to be created
#'
#' @examples
#' \dontrun{new_product_names <- getNewProducts(items, products)}
#'
#' @export
getNewProducts <- \(items, products, dummy_product = "MyCustomBakes Sale") {
  items <- do.call(rbind, items)
  items <- c(dummy_product, items[[2]]) |> unique() |>
    setdiff(products$`Product/Service Name`)
  return(items)
}

#' Create new Products
#'
#' @param products A vector of product name from [getNewProducts()]
#' @param category The category to assign to the product
#' (Default: "Cookie")
#' @param type A QuickBooks type for the product
#' (Default: "Non-Inventory", another option would be "Service")
#' @param account The Income account to assign the products too
#' (Default: "Cookie Sales")
#' @param include_description A boolean to include a message that the
#' product was generated (Default: TRUE)
#' @param output_file A csv file to export a created products to
#' (Default: "3_new_products.csv")
#'
#' @returns A tibble consisting of `Product/Service name`, `Category`,
#' `Item type`, `Income account`, and `Sales description`.
#' The data frame will be exported to output_file if the data frame is not
#' empty.
#'
#' @examples
#' \dontrun{new_products <- createProducts(products)}
#'
#' @importFrom here here
#' @importFrom tibble tibble
#' @importFrom readr write_csv
#'
#' @export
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
  if(nrow(new_products) != 0) {
    readr::write_csv(new_products, output_file)
  }
  return(invisible(new_products))
}

#' Rename Products Data Frame
#'
#' Creates a look up data frame to join products in the invoice so that they
#' can be properly imported into QUickBooks. (QuickBooks needs the category
#' listed in from of the product name)
#'
#' @param products A data frame from [readProducts()]
#' @param new_products A data frame from [createProducts()]
#'
#' @returns A data frame consisting of `New Name` and `Product/Service Name`
#'
#' @examples
#' \dontrun{rename_df <- renameProducts(products, new_products)}
#'
#' @importFrom dplyr rename select mutate
#'
#' @export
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
