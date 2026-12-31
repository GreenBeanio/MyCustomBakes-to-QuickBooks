# Read the Customers from QuickBooks
readCustomers <- \(filename = here::here("customers.xls")) {
  # Read file
  customers <- readxl::read_xls(filename)
  # Filter Fields
  customers <- customers |> dplyr::pull(`Name`)
  return(customers)
}

# Gets Customers that need to be created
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

# Create new Custoemrs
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
