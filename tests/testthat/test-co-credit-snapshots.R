library(testthat)

co_credit_params <- function(snapshot) {
  path <- system.file("extdata", "state", "2026",
                      package = "sssTaxCalculation")
  credits <- read.csv(file.path(path, "tax_state_credits.csv"))
  brackets <- read.csv(file.path(path, "tax_state_variable_brackets.csv"))
  keep <- c("ctc", "family_affordability_credit")
  
  list(
    credits = subset(credits, state == "CO" & sss_year == 2026 &
                       effective_date == snapshot & variable_name %in% keep),
    brackets = subset(brackets, state == "CO" & sss_year == 2026 &
                        effective_date == snapshot & variable_name %in% keep)
  )
}

co_household <- function(income) {
  data.frame(
    household_type = "single_parent",
    starting_income = income,
    household_size = 3,
    adult = 1,
    children = 2,
    children_under6 = 1,
    children_6plus = 1,
    child_care_cost = 0,
    eitc_credit = 0
  )
}

calculate_co_credits <- function(snapshot, income) {
  params <- co_credit_params(snapshot)
  sssTaxCalculation:::calculate_state_tax_credits(
    calculations_df = co_household(income),
    tax_state_credits_df = params$credits,
    tax_state_variable_brackets_df = params$brackets,
    state_eitc_lookup = NULL,
    state_eitc_params = NULL,
    year = 2026,
    state = "CO"
  )
}

test_that("Colorado credit snapshots use the appropriate calculation", {
  old <- calculate_co_credits(2025, 20000)
  new <- calculate_co_credits(2026, 20000)
  
  expect_equal(old$credit_ctc, 1200)
  expect_equal(old$credit_family_affordability_credit, 3048 + 2286)
  expect_equal(old$state_refundable_credits, 1200 + 3048 + 2286)
  
  expect_equal(new$credit_ctc, 1200)
  expect_equal(new$credit_family_affordability_credit, 0)
  expect_equal(new$state_refundable_credits, 1200)
})

test_that("Colorado CTC rounds income before matching brackets", {
  for (snapshot in c(2025, 2026)) {
    threshold <- if (snapshot == 2025) 26000 else 27000
    income <- threshold + c(-0.51, 0.49, 0.50, 1)
    result <- calculate_co_credits(snapshot, income)
    
    expect_equal(result$credit_ctc, c(1200, 1200, 600, 600))
  }
})
