# Load all source files
#purrr::walk(dir(here::here("R"), pattern = ".R", full.names = TRUE), source)

# Parameters
start_date <- as.Date("2026-01-01") #lubridate::floor_date(Sys.Date(), unit = "year")
end_date <- as.Date("2026-12-31") #lubridate::ceiling_date(Sys.Date(), unit = "year") - lubridate::days(1)

product_income_account <- "Cookie Sales" #"Cookie Sales"
account_detail_type <- "Sales of Product Income" #"Service/Fee Income"

product_item_type <- "Non-inventory item" #"Service"
product_category <- "Cookie"

dummy_product_name <- "MyCustomBakes Sale"

# Loading Data
invoices <- readInvoices(start_date = start_date,
                         end_date = end_date)
sales <- readSales()
products <- readProducts()
customers <- readCustomers()
accounts <- readAccounts()

# Process invoices
invoices <- processInvoices(invoices, sales)

# Get verification invoice
verfication_invoice <- verificationInvoice(invoices)

# Getting New Accounts
new_account <- createAccount(accounts = accounts, name = product_income_account)

# Getting New Customers
new_customers <- createCustomers(invoices, customers)

# Getting New Products
proc_products <- getProducts(invoices)
new_products <- getNewProducts(proc_products[[2]], products, dummy_product_name)
new_products_tib <- createProducts(new_products)

# Get rename
rename_df <- renameProducts(products, new_products_tib)

# Creating Invoices
new_invoice <- createInvoices(invoices, proc_products, rename_df,
                              dummy_product = dummy_product_name)
