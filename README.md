# MyCustomBakes Invoices to QuickBooks

This is a script to process MyCustomBakes invoices for QuickBooks imports.

## Data Exports

- MyCustomBakes
  - Invoices
    - Export to a CSV file (invoices.csv)
- QuickBooks
  - Sales & Get Paid
    - Products & Services
      - Export csv file (products.csv)
    - Sales transactions
      - Select All in Date
        - Export xls file (sales.xls)
  - Customer Hub
    - Customers
      - Export xls file (customers.xls)
  - Accounting
    - Chart of Accounts
      - Export csv file (accounts.csv)

## Imports

### Accounts

If the file `1_new_account.csv` is exported you will need to import a new account.

Navigation:

1. Accounting
2. Chart of Accounts
3. New Account
  1. Import chart of accounts

Drag the file onto the pop-up box.

Make sure that the columns are flowing through into the proper columns.

Check to verify the imports before submitting.

### Customers

If the file `2_new_customers.csv` is exported you will need to import new customers.

Navigation:

1. Customer Hub
2. Customers
3. New Customer
  1. Import customers

Browse to the file and upload it.

Make sure that the columns are flowing through into the proper columns.

Check to verify the imports before submitting.

### Products

If the file `3_new_products.csv` is exported you will need to import new products.

Navigation:

1. Sales & Get Paid
2. Products & services
3. New product/service
  1. Batch import

Browse to the file and upload it.

Make sure that the columns are flowing through into the proper columns.

Check to verify the imports before submitting.

You may run into an error where some are not uploaded on the first try.
If that occurs try to resubmit the offending products.

### Invoices

If the file `4_new_invoices.csv` is exported you will need to import new invoices.

Navigation:

1. Sales & Get Paid
2. Invoices
3. Create invoice
  1. Import invoices

Browse to the file and upload it.

Make sure that the columns are flowing through into the proper columns.
Make sure to set the Invoice Date to `YYYY-M-D`. Make sure that Item Quanity,
Item Rate, and Item are selected.

Check to verify the imports before submitting.

If you get a message that the products do not exist try again in a few minutes.
QuickBooks seems to take serveral minutes to recognize the new products are
available.
