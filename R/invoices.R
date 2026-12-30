# Reads the Invoice from MyCustomBakes
readInvoices <- \(filename = here::here("invoices.csv"),
                  start_date,
                  end_date) {
  # Read file
  invoices <- readr::read_csv(filename, show_col_types = FALSE)
  # Filter Out Cancelled Orders
  invoices <- invoices |> dplyr::filter(`Status` != "Canceled")
  # Filter Fields
  invoices <- invoices |> dplyr::select(
    `Order Number`, `Customer Name`, `Order Date`, `Fulfillment Date`, `Total`,
    `Items`, `Customer Email`, `Customer Phone`)
  # Select Dates
  invoices <- invoices |> dplyr::filter(
    (`Order Date` >= start_date & `Order Date` <= end_date) |
      (`Fulfillment Date` >= start_date & `Fulfillment Date` <= end_date))
  return(invoices)
}

# Join processed products to the invoice
joinInvoiceProducts <- \(invoices, products) {
  # I could get away with just using cbind or dplyr::bind_cols, but joining
  # is safer in case either df ever gets ordered/sorted
  invoices <- invoices |> dplyr::select(-`Items`)
  invoices <- dplyr::full_join(invoices, proc_products,
                               by = dplyr::join_by(`Order Number`))
  return(invoices)
}
