#' Read the Customers from QuickBooks
#'
#' This should be export from QuickBooks > Customer Hub > Customers
#'
#' @param filename A xls file consisting of at least the column `Name`,
#' by default it will use `customers.xls` from your working directory
#'
#' @returns
#' A dataframe with `Name`
#'
#' @examples
#' \dontrun{customers <- readCustomers()}
#'
#' @importFrom  here here
#' @importFrom readxl read_xls
#' @importFrom dplyr pull
#'
#' @export
readCustomers <- \(filename = here::here("customers.xls")) {
  # Read file
  customers <- readxl::read_xls(filename)
  # Filter Fields
  customers <- customers |> dplyr::pull(`Name`)
  return(customers)
}

#' Gets Customers that need to be created
#'
#' Finds the customers that need to be created
#'
#' @param invoices A data frame from [processInvoices()]
#' @param customers A data frame from [readCustomers()]
#'
#' @returns
#' A data frame with `Customer Name`, `Customer Email`, and `Customer Phone`
#'
#' @examples
#' \dontrun{new_customers <- getNewCustomers(invoices, customers)}
#'
#' @importFrom dplyr distinct select filter
getNewCustomers <- \(invoices, customers) {
  # Select required fields
  bake_customers <- invoices |>
    dplyr::distinct(`Customer Name`, .keep_all = TRUE) |>
    dplyr::select(`Customer Name`, `Customer Email`, `Customer Phone`)
  # Remove existing fields
  bake_customers <- bake_customers |>
    dplyr::filter(!`Customer Name` %in% customers)
  return(bake_customers)
}

#' Create new Customers
#'
#' @param invoices a data frame from [processInvoices()]
#' @param customers a data frame from [readCustomers()]
#' @param output_file A csv file to export a created account to
#' (Default: "2_new_customers.csv")
#'
#' @returns A data frame consisting of `Name`, `Email`, and `Phone`.
#' The data frame will be exported to output_file if the data frame is not
#' empty.
#'
#' @examples
#' \dontrun{new_customers <- createCustomers(invoices, customers)}
#'
#' @importFrom here here
#' @importFrom dplyr rename
#' @importFrom readr write_csv
#'
#' @export
createCustomers <- \(invoices,
                     customers,
                     output_file = here::here("2_new_customers.csv")) {
  new_customers <- getNewCustomers(invoices, customers)
  new_customers <- new_customers |> dplyr::rename(`Name` = `Customer Name`,
                                                  `Email` = `Customer Email`,
                                                  `Phone` = `Customer Phone`)
  if(nrow(new_customers) != 0) {
    readr::write_csv(new_customers, output_file)
  }
  return(invisible(new_customers))
}
