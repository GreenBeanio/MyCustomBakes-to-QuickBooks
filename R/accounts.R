#' Read the Customers from QuickBooks
#'
#' This should be export from QuickBooks > Accounting > Chart of Accounts
#'
#' @param filename A csv file consisting of at least the columns `Account name`
#' and `Account type`, by default it will use `accounts.csv` from your
#' working directory
#'
#' @returns
#' A dataframe wtih `Account name` and `Account type`
#'
#' @examples
#' \dontrun{accounts <- readAccounts()}
#'
#' @importFrom  here here
#' @importFrom readr read_csv
#' @importFrom dplyr select
#'
#' @export
readAccounts <- \(filename = here::here("accounts.csv")) {
  # Read file
  accounts <- readr::read_csv(filename, show_col_types = FALSE)
  # Filter Fields
  accounts <- accounts |> dplyr::select(`Account name`, `Account type`)
  return(accounts)
}

#' Gets Customers that need to be created
#'
#' Creates a new account if it is needed
#'
#' @param account_name An account name you want to use for your products income
#' @param accounts A df output from [readAccounts()]
#'
#' @returns
#' A string depending on if the account name is in the account list:
#' \describe {
#'  \item{"No Account"}{If the account does not exist}
#'  \item{"Not Income Account"}{If the account exists but is not a valid income account}
#'  \item{"Income Account"}{The account exists and is a valid income account}
#' }
#'
#' @examples
#' \dontrun{account_status <- checkAccountExists("Cookie Sales", accounts)}
#'
#' @importFrom dplyr filter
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

#' Helper to export an account
#'
#' Exports a new account
#'
#' @param name An account name you want to use for your products income
#' (Default: "Cookie Sales")
#' @param detail_type The detail type to use if the account is created
#' (Default: "Sales of Product Income")
#' @param output_file A csv file to export a created account to
#' (Default: "1_new_account.csv")
#'
#' @returns
#' A data frame with `Account name`, `Account type`, and `Detail type` as well
#' as exporting the data frame to a csv file at `output_file`
#'
#' @examples
#' \dontrun{new_account <- exportAccount()}
#'
#' @importFrom here here
#' @importFrom tibble tibble
#' @importFrom readr write_csv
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

#' Creates an account if needed or throws an error
#'
#' Determines if an account should be created, already exists, or is invalid
#'
#' @param accounts A data frame from [readAccounts()]
#' @param name An account name you want to use for your products income
#' (Default: "Cookie Sales")
#' @param detail_type The detail type to use if the account is created
#' (Default: "Sales of Product Income")
#' @param output_file A csv file to export a created account to
#' (Default: "1_new_account.csv")
#'
#' @returns
#' Depending on the status of the account name:
#' \describe {
#'  \item{"No Account"}{Returns a new account df and exports it as a csv}
#'  \item{"Not Income Account"}{Throws an error}
#'  \item{"Income Account"}{Returns NULL}
#' }
#'
#' @examples
#' \dontrun{new_account <- createAccount(accounts)}
#'
#' @importFrom here here
#' @importFrom tibble tibble
#' @importFrom readr write_csv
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
