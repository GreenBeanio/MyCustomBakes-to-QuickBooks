# Parameters
start_date <- lubridate::floor_date(Sys.Date(), unit = "year")
end_date <- lubridate::ceiling_date(Sys.Date(), unit = "year") - lubridate::days(1)

# Processing Data
invoices <- readInvoices(start_date = start_date,
                         end_date = end_date)
products <- readProducts()
customers <- readCustomers()

new_customers <- getNewCustomers(invoices, customers)

proc_products <- getProducts(invoices)
new_products <- getNewProducts(proc_products[[2]], products)

proc_invoices <- joinInvoiceProducts(invoices, proc_products)

