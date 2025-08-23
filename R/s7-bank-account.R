# Base BankAccount Class ----

#' Base Bank Account Class
#'
#' A fundamental bank account class that provides basic banking operations
#' including deposits, withdrawals, and balance management with proper validation.
#'
#' @param account_number character. Unique identifier for the account.
#' @param account_holder character. Name of the account holder.
#' @param initial_balance numeric. Initial account balance (must be non-negative).
#'
#' @field account_number character. Unique identifier for the account.
#' @field account_holder character. Name of the account holder.
#' @field balance numeric. Current account balance (must be non-negative).
#'
#' @examples
#' # Create a basic bank account
#' account <- BankAccount("ACC123", "John Doe", 1000)
#'
#' # Perform basic operations
#' deposit(account, 500)
#' withdraw(account, 200)
#' get_balance(account)
#' get_account_info(account)
#'
#' @export
BankAccount <- S7::new_class(
  "BankAccount",
  properties = list(
    account_number = S7::new_property(S7::class_character, default = ""),
    account_holder = S7::new_property(S7::class_character, default = ""),
    balance = S7::new_property(
      S7::class_numeric,
      default = 0,
      validator = function(value) {
        if (length(value) != 1) {
          return("Balance must be a single number")
        }
        if (value < 0) {
          return("Balance cannot be negative")
        }
        NULL
      }
    )
  ),
  constructor = function(account_number = "",
                         account_holder = "",
                         initial_balance = 0) {
    # Validate inputs
    if (nchar(account_number) == 0) {
      stop("Account number cannot be empty")
    }
    if (nchar(account_holder) == 0) {
      stop("Account holder name cannot be empty")
    }
    if (initial_balance < 0) {
      stop("Initial balance cannot be negative")
    }

    S7::new_object(
      .parent = S7::S7_object(),
      account_number = account_number,
      account_holder = account_holder,
      balance = initial_balance
    )
  }
)

# Generic Methods for BankAccount ----

#' Deposit Money to Account
#'
#' Adds a specified amount to the account balance.
#'
#' @param x A BankAccount object or its subclass.
#' @param ... Additional arguments passed to methods.
#'
#' @return The modified account object (invisibly).
#'
#' @examples
#' account <- BankAccount("ACC123", "John Doe", 1000)
#' deposit(account, 500)
#'
#' @export
deposit <- S7::new_generic("deposit", "x")

#' Deposit Money to Account
#'
#' Adds a specified amount to the account balance, ensuring the amount is positive.
#'
#' @param amount numeric. The amount to deposit (must be positive).
#'
#' @noRd
S7::method(deposit, BankAccount) <- function(x, amount, ...) {
  if (!is.numeric(amount) || length(amount) != 1 || amount <= 0) {
    stop("Deposit amount must be a positive number")
  }

  x@balance <- x@balance + amount
  cat(sprintf("Deposited $%.2f. New balance: $%.2f\n", amount, x@balance))
  invisible(x)
}

#' Withdraw Money from Account
#'
#' Removes a specified amount from the account balance, with validation
#' to prevent overdrafts (unless overridden in subclasses).
#'
#' @param x A BankAccount object or its subclass.
#' @param ... Additional arguments passed to methods.
#'
#' @return The modified account object (invisibly).
#'
#' @examples
#' account <- BankAccount("ACC123", "John Doe", 1000)
#' withdraw(account, 300)
#'
#' @export
withdraw <- S7::new_generic("withdraw", "x")

#' Withdraw Money from Account
#'
#' Removes a specified amount from the account balance, ensuring the amount is positive
#' and does not exceed the current balance.
#'
#' @param amount numeric. The amount to withdraw (must be positive).
#' @noRd
S7::method(withdraw, BankAccount) <- function(x, amount, ...) {
  if (!is.numeric(amount) || length(amount) != 1 || amount <= 0) {
    stop("Withdrawal amount must be a positive number")
  }

  if (amount > x@balance) {
    stop(sprintf("Insufficient funds. Current balance: $%.2f", x@balance))
  }

  x@balance <- x@balance - amount
  cat(sprintf("Withdrew $%.2f. New balance: $%.2f\n", amount, x@balance))
  invisible(x)
}

#' Get Account Balance
#'
#' Returns the current balance of the account.
#'
#' @param x A BankAccount object or its subclass.
#' @param ... Additional arguments (not used).
#'
#' @return numeric. The current account balance.
#'
#' @examples
#' account <- BankAccount("ACC123", "John Doe", 1000)
#' balance <- get_balance(account)
#'
#' @export
get_balance <- S7::new_generic("get_balance", "x")

#' Retrieve Account Balance
#'
#' Returns the current balance of the account.
#'
#' @export
#' @noRd
S7::method(get_balance, BankAccount) <- function(x, ...) {
  return(x@balance)
}

#' Display Account Information
#'
#' Prints detailed information about the account including account number,
#' holder name, balance, and account type.
#'
#' @param x A BankAccount object or its subclass.
#' @param ... Additional arguments (not used).
#'
#' @return NULL (prints information to console).
#'
#' @examples
#' account <- BankAccount("ACC123", "John Doe", 1000)
#' get_account_info(account)
#'
#' @export
get_account_info <- S7::new_generic("get_account_info", "x")

#' Display Account Information
#'
#' Prints detailed information about the account including account number,
#' holder name, balance, and account type.
#'
#' @export
#' @noRd
S7::method(get_account_info, BankAccount) <- function(x, ...) {
  cat("=== Account Information ===\n")
  cat(sprintf("Account Number: %s\n", x@account_number))
  cat(sprintf("Account Holder: %s\n", x@account_holder))
  cat(sprintf("Current Balance: $%.2f\n", x@balance))
  cat(sprintf("Account Type: %s\n", class(x)[[1]]))
  cat("===========================\n")
}

#' Transfer Money Between Accounts
#'
#' Transfers a specified amount from one account to another.
#'
#' @param from A BankAccount object (source account).
#' @param ... Additional arguments passed to methods.
#'
#' @return A list containing the updated 'from' and 'to' account objects (invisibly).
#'
#' @examples
#' account1 <- BankAccount("ACC123", "John Doe", 1000)
#' account2 <- BankAccount("ACC456", "Jane Smith", 500)
#' transfer(account1, account2, 200)
#'
#' @export
transfer <- S7::new_generic("transfer", "from")

#' Transfer Money Between Accounts
#'
#' Transfers a specified amount from one account to another, ensuring both accounts
#' are valid BankAccount objects and the amount is positive.
#'
#' @param to A BankAccount object (destination account).
#' @param amount numeric. The amount to transfer (must be positive).
#' @export
#' @noRd
S7::method(transfer, BankAccount) <- function(from, to, amount, ...) {
  if (!S7::S7_inherits(to, BankAccount)) {
    stop("Recipient must be a BankAccount")
  }

  if (!is.numeric(amount) || length(amount) != 1 || amount <= 0) {
    stop("Transfer amount must be a positive number")
  }

  if (amount > from@balance) {
    stop(sprintf(
      "Insufficient funds for transfer. Current balance: $%.2f",
      from@balance
    ))
  }

  from@balance <- from@balance - amount
  to@balance <- to@balance + amount

  cat(
    sprintf(
      "Transferred $%.2f from %s to %s\n",
      amount,
      from@account_number,
      to@account_number
    )
  )
  cat(sprintf("%s new balance: $%.2f\n", from@account_number, from@balance))
  cat(sprintf("%s new balance: $%.2f\n", to@account_number, to@balance))

  invisible(list(from = from, to = to))
}

# SavingsAccount ----

#' Savings Account Class
#'
#' A savings account that extends BankAccount with interest rate functionality
#' and minimum balance requirements.
#'
#' @param account_number character. Unique identifier for the account.
#' @param account_holder character. Name of the account holder.
#' @param initial_balance numeric. Initial account balance (must meet minimum balance requirement).
#' @param interest_rate numeric. Annual interest rate (between 0 and 1).
#' @param min_balance numeric. Minimum balance required to maintain the account.
#'
#' @field interest_rate numeric. Annual interest rate (between 0 and 1).
#' @field min_balance numeric. Minimum balance required to maintain the account.
#'
#' @examples
#' # Create a savings account with 3% interest rate and $100 minimum balance
#' savings <- SavingsAccount("SAV123", "John Doe", 1000,
#'                          interest_rate = 0.03, min_balance = 100)
#'
#' # Add interest
#' add_interest(savings)
#'
#' # Attempt withdrawal (respects minimum balance)
#' withdraw(savings, 500)
#'
#' @export
SavingsAccount <- S7::new_class(
  "SavingsAccount",
  parent = BankAccount,
  properties = list(
    interest_rate = S7::new_property(
      S7::class_numeric,
      default = 0.02,
      validator = function(value) {
        if (length(value) != 1 || value < 0 || value > 1) {
          return("Interest rate must be between 0 and 1")
        }
        NULL
      }
    ),
    min_balance = S7::new_property(S7::class_numeric, default = 100)
  ),
  constructor = function(account_number = "",
                         account_holder = "",
                         initial_balance = 0,
                         interest_rate = 0.02,
                         min_balance = 100) {
    # Validate inputs
    if (nchar(account_number) == 0) {
      stop("Account number cannot be empty")
    }
    if (nchar(account_holder) == 0) {
      stop("Account holder name cannot be empty")
    }
    if (initial_balance < 0) {
      stop("Initial balance cannot be negative")
    }
    if (initial_balance < min_balance) {
      stop(sprintf(
        "Initial balance must be at least $%.2f for savings account",
        min_balance
      ))
    }

    S7::new_object(
      .parent = BankAccount(account_number, account_holder, initial_balance),
      interest_rate = interest_rate,
      min_balance = min_balance
    )
  }
)

# Override withdraw method for SavingsAccount (minimum balance restriction)
#' @export
S7::method(withdraw, SavingsAccount) <- function(x, amount, ...) {
  if (!is.numeric(amount) || length(amount) != 1 || amount <= 0) {
    stop("Withdrawal amount must be a positive number")
  }

  if ((x@balance - amount) < x@min_balance) {
    stop(
      sprintf(
        "Cannot withdraw $%.2f. Minimum balance of $%.2f must be maintained. Current balance: $%.2f",
        amount,
        x@min_balance,
        x@balance
      )
    )
  }

  x@balance <- x@balance - amount
  cat(
    sprintf(
      "Withdrew $%.2f from savings account. New balance: $%.2f\n",
      amount,
      x@balance
    )
  )
  invisible(x)
}

#' Add Interest to Savings Account
#'
#' Calculates and adds interest to a savings account based on the current
#' balance and interest rate.
#'
#' @param x A SavingsAccount object.
#' @param ... Additional arguments passed to methods.
#'
#' @return The modified account object (invisibly).
#'
#' @examples
#' savings <- SavingsAccount("SAV123", "John Doe", 1000, interest_rate = 0.03)
#' add_interest(savings)
#'
#' @export
add_interest <- S7::new_generic("add_interest", "x")

#' @export
S7::method(add_interest, SavingsAccount) <- function(x, ...) {
  interest_earned <- x@balance * x@interest_rate
  x@balance <- x@balance + interest_earned
  cat(
    sprintf(
      "Interest added: $%.2f (%.1f%%). New balance: $%.2f\n",
      interest_earned,
      x@interest_rate * 100,
      x@balance
    )
  )
  invisible(x)
}

#' Get Account Information for Savings Account
#'
#' Prints detailed information about the savings account including account number,
#' holder name, balance, interest rate, and minimum balance.
#'
#' @export
#' @noRd
S7::method(get_account_info, SavingsAccount) <- function(x, ...) {
  cat("=== Savings Account Information ===\n")
  cat(sprintf("Account Number: %s\n", x@account_number))
  cat(sprintf("Account Holder: %s\n", x@account_holder))
  cat(sprintf("Current Balance: $%.2f\n", x@balance))
  cat(sprintf("Interest Rate: %.1f%%\n", x@interest_rate * 100))
  cat(sprintf("Minimum Balance: $%.2f\n", x@min_balance))
  cat("===================================\n")
}

# CheckingAccount ----

#' Checking Account Class
#'
#' A checking account that extends BankAccount with overdraft protection
#' and transaction fees.
#'
#' @param account_number character. Unique identifier for the account.
#' @param account_holder character. Name of the account holder.
#' @param initial_balance numeric. Initial account balance (must be non-negative).
#' @param overdraft_limit numeric. Maximum overdraft amount allowed.
#' @param transaction_fee numeric. Fee charged for overdraft transactions.
#'
#' @field overdraft_limit numeric. Maximum overdraft amount allowed.
#' @field transaction_fee numeric. Fee charged for overdraft transactions.
#'
#' @examples
#' # Create a checking account with $500 overdraft limit
#' checking <- CheckingAccount("CHK123", "John Doe", 1000,
#'                           overdraft_limit = 500, transaction_fee = 1.50)
#'
#' # Withdraw more than balance (uses overdraft)
#' withdraw(checking, 1200)
#'
#' @export
CheckingAccount <- S7::new_class(
  "CheckingAccount",
  parent = BankAccount,
  properties = list(
    balance = S7::new_property(
      S7::class_numeric,
      default = 0,
      validator = function(value) {
        if (length(value) != 1) {
          return("Balance must be a single number")
        }
        # Allow negative balances for overdraft protection
        NULL
      }
    ),
    overdraft_limit = S7::new_property(S7::class_numeric, default = 500),
    transaction_fee = S7::new_property(S7::class_numeric, default = 1.50)
  ),
  constructor = function(account_number = "",
                         account_holder = "",
                         initial_balance = 0,
                         overdraft_limit = 500,
                         transaction_fee = 1.50) {
    # Validate inputs
    if (nchar(account_number) == 0) {
      stop("Account number cannot be empty")
    }
    if (nchar(account_holder) == 0) {
      stop("Account holder name cannot be empty")
    }
    if (initial_balance < 0) {
      stop("Initial balance cannot be negative")
    }

    S7::new_object(
      .parent = BankAccount(account_number, account_holder, initial_balance),
      overdraft_limit = overdraft_limit,
      transaction_fee = transaction_fee
    )
  }
)

#' Withdraw Money from Checking Account
#'
#' Removes a specified amount from the checking account balance, allowing for overdrafts
#' up to the overdraft limit, and applies a transaction fee if overdraft is used.
#' This overrides withdraw method for CheckingAccount to allow for
#' overdraft protection (e.g. going negative).
#'
#' @export
#' @noRd
S7::method(withdraw, CheckingAccount) <- function(x, amount, ...) {
  if (!is.numeric(amount) || length(amount) != 1 || amount <= 0) {
    stop("Withdrawal amount must be a positive number")
  }

  total_amount <- amount
  overdraft_used <- FALSE

  # Check if overdraft is needed
  if (amount > x@balance) {
    overdraft_needed <- amount - x@balance
    if (overdraft_needed > x@overdraft_limit) {
      stop(
        sprintf(
          "Transaction denied. Amount exceeds overdraft limit. Available: $%.2f (Balance: $%.2f + Overdraft: $%.2f)",
          x@balance + x@overdraft_limit,
          x@balance,
          x@overdraft_limit
        )
      )
    }
    overdraft_used <- TRUE
    total_amount <- amount + x@transaction_fee  # Add transaction fee for overdraft
  }

  x@balance <- x@balance - total_amount

  if (overdraft_used) {
    cat(
      sprintf(
        "Withdrew $%.2f using overdraft protection (fee: $%.2f). New balance: $%.2f\n",
        amount,
        x@transaction_fee,
        x@balance
      )
    )
  } else {
    cat(
      sprintf(
        "Withdrew $%.2f from checking account. New balance: $%.2f\n",
        amount,
        x@balance
      )
    )
  }

  invisible(x)
}

#' Get Account Information for Checking Account
#'
#' Prints detailed information about the checking account including account number,
#' holder name, balance, overdraft limit, and transaction fee.
#'
#' @export
#' @noRd
S7::method(get_account_info, CheckingAccount) <- function(x, ...) {
  cat("=== Checking Account Information ===\n")
  cat(sprintf("Account Number: %s\n", x@account_number))
  cat(sprintf("Account Holder: %s\n", x@account_holder))
  cat(sprintf("Current Balance: $%.2f\n", x@balance))
  cat(sprintf("Overdraft Limit: $%.2f\n", x@overdraft_limit))
  cat(sprintf("Transaction Fee: $%.2f\n", x@transaction_fee))
  cat("====================================\n")
}
