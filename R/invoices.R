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
    `Items`, `Customer Email`, `Customer Phone`, `Payment Status`,
    `Payment Method`, `Collected`, `Amount Due`)
  # Select Dates
  invoices <- invoices |> dplyr::filter(
    (`Order Date` >= start_date & `Order Date` <= end_date) |
      (`Fulfillment Date` >= start_date & `Fulfillment Date` <= end_date))
  # Remove bad characters from Customer Name
  invoices <- invoices |> dplyr::mutate(`Customer Name` =
                                          removeQBCharacters(`Customer Name`))
  return(invoices)
}

# Read Sales (Invoices from QuickBooks)
readSales <- \(filename = here::here("sales.xls")) {
  sales <- readxl::read_xls(here::here("sales.xls"), skip = 1)
  sales <- sales |> dplyr::filter(Type == "Invoice") |>
    dplyr::select(`Date`, `No.`, `Customer`, `Amount`) |>
    dplyr::mutate(`Date` = lubridate::mdy(`Date`),
                  `No.` = as.numeric(`No.`)) |>
    dplyr::rename(
      `Order Number` = `No.`,
      `Order Date` = `Date`,
      `Customer Name` = `Customer`,
      `Total` = `Amount`)
  return(sales)
}

# Remove existing invoices
removeExistingInvoices <- \(invoices, sales) {
  invoices <- invoices |> dplyr::anti_join(sales,
                                           dplyr::join_by(
                                             `Order Number`,
                                             `Order Date`,
                                             `Customer Name`,
                                             `Total`))
  return(invoices)
}

# Pad out invoice numbers that already exist in QuickBooks
replaceUsedInvoices <- \(invoices, sales) {
  # Maintain the original order number to add a note on the order,
  # Increase from the largest existing invoice in QuickBooks because
  # when you make an invoice in QuickBooks it will increase the invoice number
  invoices <- invoices |>
    dplyr::mutate(`Original Order Number` = `Order Number`,
                  `Order Number` =
                    ifelse(`Order Number` %in% sales$`Order Number`,
                           `Order Number` - min(invoices$`Order Number`) + 1 + max(sales$`Order Number`),
                           `Order Number`))
  return(invoices)
}

# Process invoices
processInvoices <- \(invoices, sales) {
  invoices <- removeExistingInvoices(invoices = invoices,
                                     sales = sales)
  invoices <- replaceUsedInvoices(invoices = invoices,
                                  sales = sales)
  return(invoices)
}

# Invoice Payment
verificationInvoice <- \(invoices,
                         output_file = here::here("0_invoice_payments.csv")) {
  invoices <- invoices |> dplyr::select(
    `Order Number`, `Original Order Number`, `Order Date`, `Fulfillment Date`,
    `Customer Name`, `Total`, `Collected`, `Amount Due`, `Payment Status`,
    `Payment Method`) |>
    dplyr::rename(`QuickBooks` = `Order Number`,
                  `MyCustomBakes` = `Original Order Number`)
  readr::write_csv(invoices, output_file)
  return(invisible(invoices))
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

# Expand Invoices
expandInvoices <- \(invoices, products,
                    dummy_product = "MyCustomBakes Sale") {
  invoices <- joinInvoiceProducts(invoices, products)
  invoices <- invoices |> dplyr::arrange(`Order Date`)
  new_invoice <- list()
  for(ind_row in 1:nrow(invoices)) {
    cur_row <- invoices[ind_row, ]
    items <- cur_row$Items[[1]]
    cur_items <- tibble::tibble(
      `InvoiceNo` = cur_row$`Order Number`,
      `Customer` = cur_row$`Customer Name`,
      `InvoiceDate` = cur_row$`Order Date`,
      `DueDate` = cur_row$`Fulfillment Date`,
      `ItemAmount` = c(cur_row$Total, rep(0, nrow(items))),
      `Item(Product/Service)` = c(dummy_product, items$product),
      `ItemQuantity` = c(1, items$amount),
      `ItemRate` = c(cur_row$Total, rep(0, nrow(items))),
      `ItemDescription` = c(paste0("MyCustomBakes Invoice: ",
                                  cur_row$`Original Order Number`),
                             rep("", nrow(items))))
    new_invoice[[ind_row]] <- cur_items
  }
  new_invoice <- do.call(rbind, new_invoice)
  return(new_invoice)
}

# Rename Items
renameItems <- \(invoices, rename_df) {
  invoices <- invoices |>
    dplyr::left_join(rename_df,
                     dplyr::join_by(
                       `Item(Product/Service)` == `Product/Service Name`)) |>
    dplyr::select(-`Item(Product/Service)`) |>
    dplyr::rename(`Item(Product/Service)` = `New Name`)
  return(invoices)
}

# Create Invoices
createInvoices <- \(invoices,
                    products,
                    rename_df,
                    dummy_product = "MyCustomBakes Sale",
                    output_file = here::here("4_new_invoices.csv")) {
  invoices <- expandInvoices(invoices = invoices,
                                 products = products,
                                 dummy_product = dummy_product)
  invoices <- renameItems(invoices, rename_df)
  readr::write_csv(invoices, output_file)
  return(invisible(invoices))
}
