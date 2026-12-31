# Read the Customers from QuickBooks
readAccounts <- \(filename = here::here("accounts.csv")) {
  # Read file
  accounts <- readr::read_csv(filename, show_col_types = FALSE)
  # Filter Fields
  accounts <- accounts |> dplyr::select(`Account name`, `Account type`)
  return(accounts)
}

# Gets Customers that need to be created
checkAccountExists <- \(account_name, accounts) {
  # Check if the account already exists
  if(!account_name %in% accounts$`Account name`) {
    return("No Account")
  }
  temp_account <- accounts |> dplyr::filter(
    `Account name` == account_name & `Account type` == "Income")
  if(nrow(temp_account) != 1) {
    return("Not Income Account")
  }
  return("Income Account")
}

# Helper to export an account
exportAccount <- \(name = "Cookie Sales",
                   detail_type = "Sales of Product Income",
                   output_file = here::here("1_new_account.csv")) {
  new_account <- tibble::tibble(
    `Account name` = name,
    `Account type` = "Income",
    `Detail type` = detail_type)
  readr::write_csv(new_account, output_file)
  return(invisible(new_account))
}

# Creates an account if needed or throws an error
createAccount <- \(accounts,
                   name = "Cookie Sales",
                   detail_type = "Sales of Product Income",
                   output_file = here::here("1_new_account.csv")) {
  out <- switch(checkAccountExists(name, accounts),
         "No Account" = exportAccount(name = name,
                                      detail_type = detail_type,
                                      output_file = output_file),
         "Not Income Account" =
           stop("Account exists and is not a valid Income account"),
         "Income Account" = return(invisible()))
  return(invisible(out))
}
