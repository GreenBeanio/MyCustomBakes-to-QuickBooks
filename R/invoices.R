#' Reads the Invoice from MyCustomBakes
#'
#' This should be export from MyCustomBakes > Invoices
#'
#' @param filename A csv file consisting of at least the columns `Order Number`,
#' `Customer Name`, `Order Date`, `Fulfillment Date`, `Total`, `Items`,
#' `Customer Email`, `Customer Phone`, `Payment Status`, `Payment Method`,
#' `Collected`, `Amount Due`, and `Status`, by default it will use
#'  `invoices.csv` from your working directory
#'
#' @returns
#' A dataframe with `Order Number`, `Customer Name`, `Order Date`,
#' `Fulfillment Date`, `Total`, `Items`,  `Customer Email`, `Customer Phone`,
#' `Payment Status`, `Payment Method`, `Collected`, and `Amount Due`
#'
#' @examples
#' \dontrun{invoices <- readInvoices()}
#'
#' @importFrom  here here
#' @importFrom readr read_csv
#' @importFrom dplyr filter select mutate
#'
#' @export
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

#' Read Sales Invoices from QuickBooks
#'
#' This should be export from QuickBooks > Sales & Get Paid > Sales transactions
#'
#' @param filename A xls file consisting of at least the columns `Date`,
#' `No.`, `Customer`, `Amount`, and `Type`, by default it will use `sales.xls`
#' from your working directory
#'
#' @returns
#' A dataframe with `Order Number`, `Order Date`, `Customer Name`, and `Total`
#'
#' @examples
#' \dontrun{sales <- readSales()}
#'
#' @importFrom  here here
#' @importFrom readxl read_xls
#' @importFrom dplyr filter select mutate rename
#' @importFrom lubridate mdy
#'
#' @export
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

#' Remove existing invoices
#'
#' Removes MyCustomBakes invoices that already exist in QuickBooks.
#'
#' Identical meaning that the `Order Number`, `Order Date`, `Customer Name`,
#' and `Total` are identical.
#'
#' @param invoices A data frame from [readInvoices()]
#' @param sales A data frame from [readSales()]
#'
#' @returns
#' The `invoices` tibble with any identical invoices from QuickBooks removed.
#'
#' @examples
#' \dontrun{invoices <- removeExistingInvoices(invoices, sales)}
#'
#' @importFrom dplyr anti_join
removeExistingInvoices <- \(invoices, sales) {
  invoices <- invoices |> dplyr::anti_join(sales,
                                           dplyr::join_by(
                                             `Order Number`,
                                             `Order Date`,
                                             `Customer Name`,
                                             `Total`))
  return(invoices)
}

#' Repalce Used Invoices
#'
#' Pads out MyCustomBakes invoice numbers that already exist in QuickBooks
#'
#' Maintains the original order number for reconcilliation.
#' Increases from the largest existing invoice in QuickBooks because
#' when you make an invoice in QuickBooks it will increase from the
#' largest existing invoice number.
#'
#' @param invoices A data frame from [removeExistingInvoices()]
#' @param sales A data frame from [readSales()]
#'
#' @returns
#' The `invoices` tibble with the `Order Number` modified and an additional
#' `Original Order Number` column added.
#'
#' @examples
#' \dontrun{invoices <- replaceUsedInvoices(invoices, sales)}
#'
#' @importFrom dplyr mutate
replaceUsedInvoices <- \(invoices, sales) {
  invoices <- invoices |>
    dplyr::mutate(`Original Order Number` = `Order Number`,
                  `Order Number` =
                    ifelse(`Order Number` %in% sales$`Order Number`,
                           `Order Number` - min(invoices$`Order Number`) + 1 + max(sales$`Order Number`),
                           `Order Number`))
  return(invoices)
}

#' Process invoices
#'
#' Modifies the MyCustomBakes invoices by removing invoices that already exist
#' in QuickBooks and modifies any invoice numbers that already exist.
#'
#' @param invoices A data frame from [readInvoices()]
#' @param sales A data frame from [readSales()]
#'
#' @returns
#' The `invoices` tibble with the `Order Number` modified and an additional
#' `Original Order Number` column added.
#'
#' @examples
#' \dontrun{invoices <- processInvoices(invoices, sales)}
#'
#' @export
processInvoices <- \(invoices, sales) {
  invoices <- removeExistingInvoices(invoices = invoices,
                                     sales = sales)
  invoices <- replaceUsedInvoices(invoices = invoices,
                                  sales = sales)
  return(invoices)
}

#' Verification Invoice
#'
#' Creates a supplemental csv file to help you verify invoices in QuickBooks
#'
#' @param invoices A data frame from [processInvoices()]
#' @param output_file A csv file to export the supplemental csv file to
#' (Default: "0_invoice_payments.csv")
#'
#' @returns
#' The `invoices` tibble with the `Order Number` modified and an additional
#' `Original Order Number` column added.
#' The data frame will be exported to output_file if the data frame is not
#' empty.
#'
#' @examples
#' \dontrun{invoice_verification <- verificationInvoice(invoices)}
#'
#' @importFrom here here
#' @importFrom dplyr select rename
#' @importFrom readr write_csv
#'
#' @export
verificationInvoice <- \(invoices,
                         output_file = here::here("0_invoice_payments.csv")) {
  invoices <- invoices |> dplyr::select(
    `Order Number`, `Original Order Number`, `Order Date`, `Fulfillment Date`,
    `Customer Name`, `Total`, `Collected`, `Amount Due`, `Payment Status`,
    `Payment Method`) |>
    dplyr::rename(`QuickBooks` = `Order Number`,
                  `MyCustomBakes` = `Original Order Number`)
  if(nrow(invoices) != 0) {
    readr::write_csv(invoices, output_file)
  }
  return(invisible(invoices))
}

#' Join Invoice and Products
#'
#' Joins invoices and products back together.
#'
#' @param invoices A data frame from [processInvoices()]
#' @param products A data frame from [getProducts()]
#'
#' @returns Returns the `invoices` data frame with the `items` column replaced
#' with tibbles containing the products in that invoice.
#'
#' @examples
#' \dontrun{invoices <- joinInvoiceProducts(invoices, products)}
#'
#' @importFrom dplyr select full_join join_by
joinInvoiceProducts <- \(invoices, products) {
  # I could get away with just using cbind or dplyr::bind_cols, but joining
  # is safer in case either df ever gets ordered/sorted
  invoices <- invoices |> dplyr::select(-`Items`)
  invoices <- dplyr::full_join(invoices, proc_products,
                               by = dplyr::join_by(`Order Number`))
  return(invoices)
}

#' Expands Invoices
#'
#' Expands invoices into having multiple rows for every product in its tibble.
#'
#' @param invoices A data frame from [processInvoices()]
#' @param products A data frame from [getProducts()]
#' @param dummy_product The name of the dummy product to use to record the
#' actual invoices total.
#'
#' @returns Returns a data frame with the following columns:
#' \itemize{
#'  \item `InvoiceNo`
#'  \item `Customer`
#'  \item `InvoiceDate`
#'  \item `DueDate`
#'  \item `ItemAmount`
#'  \item `Item(Product/Service)`
#'  \item `ItemQuantity`
#'  \item `ItemRate`
#'  \item `ItemDescription`
#' }
#'
#' @examples
#' \dontrun{invoices <- expandInvoices(invoices, products)}
#'
#' @importFrom dplyr arrange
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

#' Rename Invoice Items
#'
#' Renames products in an invoice item to use QuickBooks safe names
#'
#' @param invoices A data frame from [expandInvoices()]
#' @param rename_df A data frame from [renameProducts()]
#'
#' @returns The invoices data frame with the product names modified
#'
#' @examples
#' \dontrun{invoices <- renameItems(invoices, rename_df)}
#'
#' @importFrom dplyr left_join join_by select rename
renameItems <- \(invoices, rename_df) {
  invoices <- invoices |>
    dplyr::left_join(rename_df,
                     dplyr::join_by(
                       `Item(Product/Service)` == `Product/Service Name`)) |>
    dplyr::select(-`Item(Product/Service)`) |>
    dplyr::rename(`Item(Product/Service)` = `New Name`)
  return(invoices)
}

#' Create Invoices
#'
#' xxxxxxxxx
#'
#' @param invoices A data frame from [processInvoices()]
#' @param products A data frame from [getProducts()]
#' @param rename_df A data frame from [renameProducts()]
#' @param dummy_product The name of the dummy product to use to record the
#' actual invoices total.
#' @param output_file A csv file to export a created products to
#' (Default: "4_new_invoices.csv")
#'
#' @returns Returns a data frame with the following columns:
#' \itemize{
#'  \item `InvoiceNo`
#'  \item `Customer`
#'  \item `InvoiceDate`
#'  \item `DueDate`
#'  \item `ItemAmount`
#'  \item `Item(Product/Service)`
#'  \item `ItemQuantity`
#'  \item `ItemRate`
#'  \item `ItemDescription`
#' }
#' The data frame will be exported to output_file if the data frame is not
#' empty.
#'
#' @examples
#' \dontrun{invoices <- createInvoices(invoices, proc_products, rename_df)}
#'
#' @importFrom readr write_csv
#'
#' @export
createInvoices <- \(invoices,
                    products,
                    rename_df,
                    dummy_product = "MyCustomBakes Sale",
                    output_file = here::here("4_new_invoices.csv")) {
  invoices <- expandInvoices(invoices = invoices,
                                 products = products,
                                 dummy_product = dummy_product)
  invoices <- renameItems(invoices, rename_df)
  if(nrow(invoices) != 0) {
    readr::write_csv(invoices, output_file)
  }
  return(invisible(invoices))
}
