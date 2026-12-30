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
