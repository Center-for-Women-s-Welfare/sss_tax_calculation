# R/tax_state.R
# State tax functions: payroll, taxable income, credits, and final tax

# ---------- STATE PAYROLL TAXES -----------------------------------

#' Get a State Payroll Tax Parameter
#'
#' Extracts a single numeric parameter value (e.g., rate, wage cap, flat tax)
#' for a given payroll program from the state payroll parameters dataframe.
#'
#' @param df Dataframe of state payroll parameters (program, variable, value)
#' @param program Payroll program name (e.g., "SUI", "WBF")
#' @param variable Parameter name to extract (e.g., "rate", "wage_cap", "flat_tax")
#' @return Numeric parameter value, or NA_real_ if not found
get_state_payroll_param <- function(df, program, variable) {
  value <- df %>%
    dplyr::filter(program == !!program, variable == !!variable) %>%
    dplyr::pull(value)
  if (length(value) == 0) return(NA_real_)
  as.numeric(value)
}

#' Get a Flat-Rate Program Tax Amount
#'
#' Looks up the flat-dollar tax amount for a payroll program that charges a
#' fixed amount rather than a rate-based tax (e.g., Workers' Benefit
#' Fund-style programs).
#'
#' @param df Dataframe of state payroll parameters (program, variable, value)
#' @param program Payroll program name to look up
#' @return Numeric flat tax amount, or 0 if the program has no flat_tax entry
get_flat_program_tax <- function(df, program) {
  value <- df %>%
    dplyr::filter(program == !!program, variable == "flat_tax") %>%
    dplyr::pull(value)
  if (length(value) == 0) return(0)
  as.numeric(value)
}

#' Calculate Payroll Tax for a Single Program
#'
#' Applies a flat rate (optionally capped by a wage limit) to an income vector
#' for a single state payroll tax program.
#'
#' @param income Numeric vector of income subject to the tax
#' @param rate Tax rate to apply (NA or 0 yields no tax)
#' @param cap Wage cap above which income is not taxed (NA or Inf means uncapped)
#' @return Numeric vector of tax amounts
calculate_program_tax <- function(income, rate, cap) {
  if (is.na(rate) || rate == 0) return(0)
  if (is.na(cap) || is.infinite(cap)) {
    income * rate
  } else {
    pmin(income, cap) * rate
  }
}

#' Calculate State Payroll Taxes
#'
#' Applies all state-level payroll tax programs (e.g., SUI, WBF) found in
#' `tax_state_payroll_df`, summing per-program taxes into a `state_payroll_tax`
#' total. Married households split income in half before applying program rates,
#' matching federal payroll tax treatment.
#'
#' @param calculations_df Dataframe with starting_income and household_type
#' @param tax_state_payroll_df Dataframe of state payroll parameters already
#'   filtered to the target year and state (program, variable, value columns)
#' @param year Tax year, used only in the diagnostic message when no programs are found
#' @param state State postal code, used only in the diagnostic message when no programs are found
#' @return Dataframe with one `payroll_tax_<program>` column per program plus a
#'   `state_payroll_tax` total column added
calculate_state_payroll_taxes <- function(calculations_df, tax_state_payroll_df, year, state) {
  
  state_params <- tax_state_payroll_df
  
  if (nrow(state_params) == 0) {
    message("No state payroll taxes for ", state, " in ", year)
    calculations_df$state_payroll_tax <- 0
    return(calculations_df)
  }
  
  programs <- unique(state_params$program)
  
  calculations_df <- calculations_df %>% dplyr::mutate(state_payroll_tax = 0)
  
  for (program in programs) {
    # Each program can be either:
    # - flat amount (flat_tax), or
    # - rate * min(income, wage_cap)
    # If both exist, flat_tax takes precedence in current implementation.
    rate <- get_state_payroll_param(state_params, program, "rate")
    cap  <- get_state_payroll_param(state_params, program, "wage_cap")
    flat <- get_state_payroll_param(state_params, program, "flat_tax")
    
    tax_column <- paste0("payroll_tax_", gsub(" ", "_", tolower(program)))
    
    calculations_df <- calculations_df %>%
      dplyr::mutate(
        # Match federal payroll treatment: split married household income evenly.
        income_for_tax = dplyr::if_else(household_type == "married", 
                                        starting_income / 2, 
                                        starting_income),
        !!tax_column   := if (!is.na(flat) && flat > 0) flat else dplyr::if_else(household_type == "married", 2 * calculate_program_tax(income_for_tax, rate, cap), calculate_program_tax(income_for_tax, rate, cap)),
        # Accumulate all program-specific payroll taxes into one state total.
        state_payroll_tax = state_payroll_tax + !!rlang::sym(tax_column)
      )
  }
  
  calculations_df <- calculations_df %>% dplyr::select(-income_for_tax)
  return(calculations_df)
}


# ---------- STATE TAXABLE INCOME -----------------------------------

#' Calculate State Taxable Income
#'
#' Derives `state_taxable_income` by subtracting all state-level
#' taxable-income adjustments (standard deduction, exemptions, and
#' special-case deductions such as renters/commuter deductions) from
#' `starting_income`.
#'
#' Adjustments are read from `tax_state_adjustments_all_df` (already filtered
#' to year/state). Each `variable_name` provides either a flat per-filing-status
#' value or an income-bracketed value, transformed via [apply_calculation_method()].
#' State-specific formulas (renters/commuter deductions, CDCTC subtraction) are
#' applied afterward via the special-case helpers in `tax_state_special_cases.R`.
#'
#' @param calculations_df Dataframe with starting_income, household_type,
#'   child_care_cost, and any other columns referenced
#'   by state adjustment methods
#' @param tax_state_adjustments_all_df Dataframe of state TI-adjustment
#'   parameters already filtered to the target year and state
#' @param state State postal code, used for diagnostic warnings and
#'   special-case dispatch
#' @param debug If TRUE, print a summary of deduction components and
#'   final taxable income
#' @return Dataframe with per-adjustment columns, `total_state_deductions`,
#'   and `state_taxable_income` added
calculate_state_taxable_income <- function(calculations_df,
                                           tax_state_adjustments_all_df,
                                           state,
                                           debug = FALSE) {
  if (!"state_filing_status" %in% names(calculations_df)) {
    calculations_df <- calculations_df %>%
      dplyr::mutate(state_filing_status = household_type)
  }
  
  state_adjustments <- tax_state_adjustments_all_df %>%
    dplyr::filter(type == "taxable_income_subtraction")
  
  state_adjustments <- state_adjustments %>%
    dplyr::mutate(
      calculation_method = trimws(calculation_method),
      filing_status      = trimws(filing_status),
      variable_name      = trimws(variable_name)
    )
  
  calculation_vars <- unique(state_adjustments$variable_name)
  
  # Instead of a fixed variable-name whitelist, detect "special-case" TI adjustment
  # variables by whether they have more than one distinct calculation_method for the
  # same variable_name (e.g. renters_deduction: renters_formula_cap + renters_formula_rate,
  # or renters_formula_min alone still counts as 1 — see note below), OR whether they are
  # known auxiliary parameter rows consumed by a dedicated handler rather than applied
  # directly as a deduction.
  
  method_counts <- state_adjustments %>%
    dplyr::group_by(variable_name) %>%
    dplyr::summarise(n_methods = dplyr::n_distinct(calculation_method), .groups = "drop")
  
  multi_method_vars <- method_counts %>%
    dplyr::filter(n_methods > 1) %>%
    dplyr::pull(variable_name)
  
  # Auxiliary/parameter-only variables that a dedicated handler reads directly
  # (they should never be added as an ordinary deduction column via the generic loop).
  auxiliary_param_vars <- c("renters_deduction",
    "low_middle_income_exemption",
    "lmi_agi_limit", "lmi_base_income", "lmi_phaseout_rate", "lmi_base_exemption",
    "property_tax_deduction",
    "property_tax_deduction_income_floor", "property_tax_rate",
    "property_tax_deduction_cap", "property_tax_deduction_choice"
  )
  
  special_cases <- union(multi_method_vars, auxiliary_param_vars)  
  general_vars  <- setdiff(calculation_vars, special_cases)
  
  for (var in general_vars) {
    rows   <- state_adjustments %>% dplyr::filter(variable_name == var)
    method <- unique(rows$calculation_method)
    
    if (length(method) != 1) {
      warning(glue::glue("Variable '{var}' has multiple or missing calculation_method entries."))
      next
    }
    
    if (all(is.na(rows$income_min))) {
      # Flat parameter by filing status, then transformed by calculation_method.
      # Example: dependent_exemption may be multiplied by children via method logic.
      value_df <- rows %>% dplyr::select(filing_status, value)
      
      calculations_df <- calculations_df %>%
        dplyr::left_join(value_df, by = c("state_filing_status" = "filing_status"))
      
      calculations_df[[var]] <- apply_calculation_method(
        value_vector    = calculations_df$value,
        method          = method,
        calculations_df = calculations_df,
        var_name        = var
      )
      
      calculations_df <- calculations_df %>% dplyr::select(-value)
    } else {
      # Bracketed parameter: match by filing status + starting_income range.
      # Keep first match per row to avoid duplicate bracket joins.
      df_bracketed <- calculations_df %>%
        dplyr::mutate(row_id = dplyr::row_number()) %>%
        fuzzyjoin::fuzzy_left_join(
          rows,
          by = c("state_filing_status" = "filing_status",
                 "starting_income"     = "income_min",
                 "starting_income"     = "income_max"),
          match_fun = list(`==`, `>=`, `<=`)
        ) %>%
        dplyr::group_by(row_id) %>%
        dplyr::slice(1) %>%
        dplyr::ungroup() %>%
        dplyr::mutate(!!var := value) %>%
        dplyr::select(row_id, !!var)
      
      calculations_df <- calculations_df %>%
        dplyr::mutate(row_id = dplyr::row_number()) %>%
        dplyr::left_join(df_bracketed, by = "row_id") %>%
        dplyr::select(-row_id)
    }
  }
  
  # === Apply special-case formulas ===
  # State-specific deduction logic that cannot be represented by a single
  # generic value/method row in the adjustment table.
  calculations_df <- apply_renters_deduction(calculations_df, state_adjustments, calculation_vars)
  calculations_df <- apply_commuter_deduction(calculations_df, state_adjustments, calculation_vars)
  calculations_df <- apply_low_middle_income_exemption(calculations_df, state_adjustments, calculation_vars)
  calculations_df <- apply_property_tax_deduction(calculations_df, state_adjustments, calculation_vars)
  
  # === Compute state_cdctc_subtraction (e.g., ID) ===
  if ("cdctc_subtraction_max" %in% names(calculations_df)) {
    calculations_df <- calculations_df %>%
      dplyr::mutate(state_cdctc_subtraction = pmin(
        dplyr::coalesce(child_care_cost, 0) * 12,
        dplyr::coalesce(cdctc_subtraction_max, 0),
        starting_income
      ))
  } else {
    calculations_df <- calculations_df %>%
      dplyr::mutate(state_cdctc_subtraction = 0)
  }
  
  # === Total deductions and taxable income ===
  # Build in a fixed order so deduction components are transparent for review
  total_vars <- c(
    "standard_deduction", "personal_exemption", "dependent_exemption",
    "state_health_ins_deductible", "cdctc_subtraction_max", "state_cdctc_subtraction",
    setdiff(calculation_vars, c("standard_deduction", "personal_exemption",
                                "dependent_exemption", "state_health_ins_deductible",
                                "cdctc_subtraction_max"))
  )
  
  for (col in total_vars) {
    if (!col %in% names(calculations_df)) {
      calculations_df <- calculations_df %>%
        dplyr::mutate(!!rlang::sym(col) := 0)
    } else {
      calculations_df <- calculations_df %>%
        dplyr::mutate(!!rlang::sym(col) := dplyr::coalesce(.data[[col]], 0))
    }
  }
  
  calculations_df <- calculations_df %>%
    dplyr::mutate(
      # `state_health_ins_deductible` is treated as a boolean flag:
      # 1 => include esi_premium_deduction, else exclude it.
      total_state_deductions = standard_deduction +
        personal_exemption +
        dependent_exemption +
        dplyr::if_else(state_health_ins_deductible == 1, esi_premium_deduction, 0) +
        state_cdctc_subtraction +
        rowSums(dplyr::across(dplyr::all_of(setdiff(calculation_vars, c(
          "standard_deduction", "personal_exemption", "dependent_exemption",
          "state_health_ins_deductible", "cdctc_subtraction_max"
        )))), na.rm = TRUE),
      state_taxable_income = pmax(starting_income - total_state_deductions, 0)
    )
  
  missing_vars <- setdiff(calculation_vars, names(calculations_df))
  if (length(missing_vars) > 0) {
    warning(glue::glue(
      "State '{state}' is missing the following TI variables in the final calculations_df: ",
      "{paste(missing_vars, collapse = ', ')}"
    ))
  }
  
  if (debug) {
    print(calculations_df %>%
            dplyr::select(starting_income, dplyr::all_of(total_vars),
                          total_state_deductions, state_taxable_income) %>%
            utils::head(10))
    print(glue::glue("State taxable income variables: {paste(total_vars, collapse = ', ')}"))
  }
  
  calculations_df
}


# ---------- STATE TAX CREDITS ---------------------------------------

# This is a handler for credits that have different amounts for school-age
# children vs. younger children, and that are additive across multiple
# components (e.g., CO Family Affordability Tax Credit).
.calculate_additive_credit <- function(calculations_df, credit_rows, bracket_rows, var) {
  component_columns <- list(
    per_child_under6 = "children_under6",
    per_child_6plus = "children_6plus"
  )
  
  methods <- unique(credit_rows$calculation_method)
  if (anyNA(methods) || any(!methods %in% names(component_columns))) {
    stop("Unsupported additive component method for credit '", var, "'.")
  }
  
  required <- c(
    "starting_income", "children",
    unique(unlist(component_columns[methods], use.names = FALSE))
  )
  missing <- setdiff(required, names(calculations_df))
  if (length(missing) > 0L) {
    stop("Credit '", var, "' requires columns: ", paste(missing, collapse = ", "), ".")
  }
  
  if (any(vapply(
    calculations_df[required],
    function(x) !is.numeric(x) || any(!is.finite(x)) || any(x < 0),
    logical(1)
  ))) {
    stop("Credit '", var, "' requires nonnegative, finite income and child counts.")
  }
  if (anyNA(calculations_df$state_filing_status)) {
    stop("Credit '", var, "' requires a non-missing state filing status.")
  }
  
  snapshots <- unique(as.character(credit_rows$effective_date))
  bracket_snapshots <- unique(as.character(bracket_rows$effective_date))
  if (length(snapshots) != 1L || is.na(snapshots) ||
      anyNA(bracket_snapshots) || any(bracket_snapshots != snapshots)) {
    stop(
      "Credit '", var, "' requires one matching credit snapshot; ",
      "set state_credit_effective_date."
    )
  }
  
  flags <- unique(credit_rows$refundable)
  if (length(flags) != 1L || is.na(flags) || !flags %in% c(0, 1)) {
    stop("Credit '", var, "' must have one refundable flag (0 or 1).")
  }
  
  credit_rows$filing_status[is.na(credit_rows$filing_status)] <- "all"
  bracket_rows$filing_status[is.na(bracket_rows$filing_status)] <- "all"
  
  if (anyDuplicated(credit_rows[c("calculation_method", "filing_status")])) {
    stop("Duplicate additive component definitions for credit '", var, "'.")
  }
  if (anyNA(bracket_rows$calculation_method) ||
      any(!bracket_rows$calculation_method %in% methods)) {
    stop("Bracket method has no matching component for credit '", var, "'.")
  }
  
  for (i in seq_len(nrow(bracket_rows))) {
    bracket <- bracket_rows[i, , drop = FALSE]
    if (!any(
      credit_rows$calculation_method == bracket$calculation_method &
      (bracket$filing_status == "all" |
       credit_rows$filing_status %in% c(bracket$filing_status, "all"))
    )) {
      stop("Bracket filing status has no matching component for credit '", var, "'.")
    }
  }
  
  if (nrow(bracket_rows) > 0L &&
      (anyNA(bracket_rows$income_min) || anyNA(bracket_rows$income_max) ||
       anyNA(bracket_rows$value) ||
       any(bracket_rows$income_min > bracket_rows$income_max))) {
    stop("Invalid additive component brackets for credit '", var, "'.")
  }
  
  if (nrow(bracket_rows) > 0L) {
    overlaps <- bracket_rows %>%
      dplyr::group_by(calculation_method, filing_status, num_children) %>%
      dplyr::arrange(income_min, .by_group = TRUE) %>%
      dplyr::summarise(
        overlap = any(income_min <= dplyr::lag(cummax(income_max), default = -Inf)),
        .groups = "drop"
      )
    if (any(overlaps$overlap)) {
      stop("Overlapping additive component brackets for credit '", var, "'.")
    }
  }
  
  total <- rep(0, nrow(calculations_df))
  
  for (method in methods) {
    definitions <- credit_rows[
      credit_rows$calculation_method == method, , drop = FALSE
    ]
    method_brackets <- bracket_rows[
      bracket_rows$calculation_method == method, , drop = FALSE
    ]
    
    for (i in seq_len(nrow(definitions))) {
      definition <- definitions[i, , drop = FALSE]
      fs <- definition$filing_status[[1]]
      
      eligible <- if (fs == "all") {
        !calculations_df$state_filing_status %in%
          setdiff(definitions$filing_status, "all")
      } else {
        calculations_df$state_filing_status == fs
      }
      idx <- which(eligible)
      brackets <- method_brackets[
        fs == "all" | method_brackets$filing_status %in% c(fs, "all"), , drop = FALSE
      ]
      
      if (nrow(brackets) > 0L && !is.na(definition$value[[1]])) {
        stop("Credit '", var, "' has both flat and bracket values for component ", method, ".")
      }
      if (nrow(brackets) == 0L && is.na(definition$value[[1]])) {
        stop("Credit '", var, "' has no values for component ", method, " (", fs, ").")
      }
      if (length(idx) == 0L) next
      
      if (nrow(brackets) > 0L) {
        bracket_income <- floor(calculations_df$starting_income[idx] + 0.5)
        values <- .bracket_lookup(
          income = bracket_income,
          filing_status = calculations_df$state_filing_status[idx],
          bracket_df = brackets,
          children = calculations_df$children[idx]
        )
        
        for (j in which(is.na(values))) {
          relevant <- brackets[
            brackets$filing_status %in%
              c(calculations_df$state_filing_status[idx[j]], "all") &
              (is.na(brackets$num_children) |
                 brackets$num_children == calculations_df$children[idx[j]]),
            , drop = FALSE
          ]
          income <- bracket_income[j]
          if (nrow(relevant) > 0L && !is.na(income) &&
              income >= min(relevant$income_min) &&
              income <= max(relevant$income_max)) {
            stop("Income falls in a bracket gap for credit '", var, "', component ", method, ".")
          }
        }
        values[is.na(values)] <- 0
      } else {
        values <- rep(definition$value[[1]], length(idx))
      }
      
      total[idx] <- total[idx] + apply_calculation_method(
        values, method, calculations_df[idx, , drop = FALSE], var_name = var
      )
    }
  }
  
  list(value = total, refundable = as.integer(flags[[1]]))
}

#' Calculate State Tax Credits
#'
#' Applies state-level tax credits — both flat/per-unit credits and
#' income-bracketed credits from `tax_state_credits_df` and
#' `tax_state_variable_brackets_df` — accumulating them into
#' `state_nonrefundable_credits` and `state_refundable_credits`. Each credit's
#' value is resolved via [apply_calculation_method()].
#'
#' Also dispatches to special-case credit formulas (CA EITC, CA Young Child
#' Tax Credit, WA Working Families Tax Credit, IA combined childcare credit
#' cap) when the state's `calculation_method` contains a `special_*` indicator.
#'
#' @param calculations_df Dataframe with starting_income, household_type,
#'   children, child_care_cost, eitc_credit, and related columns
#' @param tax_state_credits_df Dataframe of state credit parameters already
#'   filtered to the target year and state
#' @param tax_state_variable_brackets_df Dataframe of state variable-bracket
#'   parameters already filtered to the target year and state
#' @param state_eitc_lookup Pre-built state EITC lookup list from
#'   `build_state_eitc_lookup()`, constructed before the solver loop
#' @param state_eitc_params State EITC-style credit parameters (e.g., WA WFTC)
#'   already filtered to year/state, passed through to
#'   [apply_state_eitc_style_credit()]
#' @param year Tax year, used only in the diagnostic message when no credits
#'   are found
#' @param state State postal code, used for diagnostic messaging and
#'   special-case dispatch (e.g., "IA", "CA", "WA")
#' @param debug If TRUE, print a summary of computed credit columns and totals
#' @return Dataframe with per-credit `credit_<name>` columns plus
#'   `state_nonrefundable_credits` and `state_refundable_credits` totals added
calculate_state_tax_credits <- function(calculations_df,
                                        tax_state_credits_df,
                                        tax_state_variable_brackets_df,
                                        state_eitc_lookup,
                                        state_eitc_params,
                                        year,
                                        state,
                                        debug = FALSE) {
  if (!"state_filing_status" %in% names(calculations_df)) {
    calculations_df <- calculations_df %>%
      dplyr::mutate(state_filing_status = household_type)
  }
  
  # Remove pre-existing credit columns/totals to avoid carryover across iterations
  calculations_df <- calculations_df %>%
    dplyr::select(
      # Recompute credit columns each iteration to avoid carryover from previous
      # starting_income guesses.
      -tidyselect::matches("^credit_"),
      -tidyselect::any_of(c("state_nonrefundable_credits", "state_refundable_credits"))
    )
  
  # 1) Build combined credit table: main sheet + variable_brackets (type == "credit")
  base_credits    <- tax_state_credits_df
  brackets_credit <- tax_state_variable_brackets_df %>%
    dplyr::filter(type == "credit")
  
  # Credits that have different values for younger and older children
  additive_credit_vars <- base_credits %>%
    dplyr::filter(variable_name == "family_affordability_credit") %>%
    dplyr::group_by(variable_name) %>%
    dplyr::filter(dplyr::n_distinct(calculation_method) > 1L) %>%
    dplyr::ungroup() %>%
    dplyr::pull(variable_name) %>%
    unique()
  additive_results <- list()
  
  for (var in intersect(additive_credit_vars, base_credits$variable_name)) {
    additive_results[[var]] <- .calculate_additive_credit(
      calculations_df,
      base_credits %>% dplyr::filter(variable_name == var),
      brackets_credit %>% dplyr::filter(variable_name == var),
      var
    )
  }
  
  if (nrow(brackets_credit) > 0) {
    base_ref <- base_credits %>%
      dplyr::select(variable_name, refundable) %>%
      dplyr::distinct()
    
    brackets_credit <- brackets_credit %>%
      dplyr::left_join(base_ref, by = "variable_name")
    
    vars_with_brackets <- unique(brackets_credit$variable_name)
    
    base_credits <- base_credits %>%
      dplyr::filter(
        !(variable_name %in% vars_with_brackets & is.na(income_min) & is.na(income_max))
      )
    
    state_credits <- dplyr::bind_rows(base_credits, brackets_credit)
  } else {
    state_credits <- base_credits
  }
  
  if (nrow(state_credits) == 0L) {
    if (debug) message("No state credits found for ", state, " in ", year, ".")
    return(
      calculations_df %>%
        dplyr::mutate(
          state_nonrefundable_credits = 0,
          state_refundable_credits    = 0
        )
    )
  }
  
  state_credits <- state_credits %>%
    dplyr::mutate(
      refundable         = dplyr::coalesce(as.integer(trimws(as.character(refundable))), 0L),
      calculation_method = trimws(calculation_method),
      filing_status      = trimws(filing_status),
      variable_name      = trimws(variable_name)
    )
  
  # Detect "special" credit variables the same way we now detect special TI-adjustment
  # variables: by counting distinct calculation_method values per variable_name, rather
  # than relying exclusively on a "^special_" naming convention in calculation_method. A variable_name
  # with more than one method (e.g. multiple parameter rows feeding one formula, like
  # child_dependent_care's percent_of_fed_cdctc / percent_of_fed_cdctc_estimate /
  # ny_pre2026_federal_brackets) is treated as special and excluded from the generic loop.
  
  method_counts <- state_credits %>%
    dplyr::filter(!is.na(calculation_method)) %>%
    dplyr::group_by(variable_name) %>%
    dplyr::summarise(n_methods = dplyr::n_distinct(calculation_method), .groups = "drop")
  
  multi_method_credit_vars <- method_counts %>%
    dplyr::filter(n_methods > 1) %>%
    dplyr::pull(variable_name)
  
  # Variables consumed only as auxiliary parameters by a dedicated handler (never a
  # standalone credit column produced by the generic per-filing-status/bracket loop).
  auxiliary_credit_param_vars <- c(
    "early_childhood_pct", "early_childhood_max"
  )
  
  # Variables whose calculation is fully delegated to a dedicated apply_*()/calculate_*()
  # handler further below, even if they currently have only one method row.
  delegated_credit_vars <- c(
    "child_dependent_care",
    "property_tax_credit",
    "special_wa_wftc"
  )
  
  special_credit_vars <- union(
    multi_method_credit_vars,
    union(additive_credit_vars, union(auxiliary_credit_param_vars, delegated_credit_vars))
  )
  
  credit_vars <- state_credits %>%
    dplyr::filter(!grepl("^special_", calculation_method)) %>%
    dplyr::pull(variable_name) %>%
    unique() %>%
    setdiff(c("dummy", special_credit_vars))  
  calculations_df <- calculations_df %>%
    dplyr::mutate(
      state_nonrefundable_credits = 0,
      state_refundable_credits    = 0
    )
  
  # Guard rails: ensure base columns are present and non-NA
  needed_bases <- c("household_size", "children", "child_care_cost",
                    "eitc_credit", "starting_income")
  for (col in needed_bases) {
    if (!col %in% names(calculations_df)) {
      calculations_df[[col]] <- 0
    } else {
      calculations_df[[col]] <- dplyr::coalesce(calculations_df[[col]], 0)
    }
  }
  
  # 2) General credit loop
  for (var in credit_vars) {
    rows   <- state_credits %>% dplyr::filter(variable_name == var)
    method <- unique(rows$calculation_method)
    
    if (length(method) != 1 || is.na(method)) {
      warning(glue::glue("Credit '{var}' has multiple or missing calculation_method entries."))
      next
    }
    method <- method[[1]]
    
    refundable_flag <- unique(rows$refundable)
    if (length(refundable_flag) != 1 || is.na(refundable_flag)) {
      warning(glue::glue(
        "Credit '{var}' has multiple or missing refundable flags; defaulting to nonrefundable (0)."
      ))
      refundable_flag <- 0L
    } else {
      refundable_flag <- as.integer(refundable_flag[[1]])
    }
    
    credit_col <- paste0("credit_", tolower(var))
    
    if (all(is.na(rows$income_min))) {
      # Flat credit value by filing status (before method transformation).
      value_df <- rows %>% dplyr::select(filing_status, value)
      
      tmp <- calculations_df %>%
        dplyr::left_join(value_df, by = c("state_filing_status" = "filing_status"))
      
      tmp[[credit_col]] <- apply_calculation_method(
        value_vector    = tmp$value,
        method          = method,
        calculations_df = calculations_df,
        var_name        = var
      )
      
      calculations_df[[credit_col]] <- dplyr::coalesce(tmp[[credit_col]], 0)
      
    } else {
      # Income-bracketed credit value with filing-status-specific match and "all"
      # fallback handled by .bracket_lookup().
      matched_values <- .bracket_lookup(
        income = floor(calculations_df$starting_income + 0.5),
        filing_status = calculations_df$state_filing_status,
        bracket_df    = rows,
        children      = calculations_df$children
      )
      
      credit_values <- apply_calculation_method(
        value_vector    = matched_values,
        method          = method,
        calculations_df = calculations_df,
        var_name        = var
      )
      
      calculations_df[[credit_col]] <- dplyr::coalesce(credit_values, 0)
    }
    
    if (refundable_flag == 1L) {
      # Refundable credits can drive net state liability below zero.
      calculations_df <- calculations_df %>%
        dplyr::mutate(state_refundable_credits = state_refundable_credits + .data[[credit_col]])
    } else {
      # Nonrefundable credits are capped later in finalization.
      calculations_df <- calculations_df %>%
        dplyr::mutate(state_nonrefundable_credits = state_nonrefundable_credits + .data[[credit_col]])
    }
  }
  
  # Add any additive credit results to the calculations_df and update totals
  for (var in names(additive_results)) {
    result <- additive_results[[var]]
    calculations_df[[paste0("credit_", tolower(var))]] <- result$value
    total_col <- if (result$refundable == 1L) {
      "state_refundable_credits"
    } else {
      "state_nonrefundable_credits"
    }
    calculations_df[[total_col]] <- calculations_df[[total_col]] + result$value
  }
  
  # Special-case credit formulas
  # These handlers add state-specific credits not representable in the generic
  # loop via a single method/value mapping.
  if ("special_ca_eitc" %in% state_credits$calculation_method) {
    calculations_df <- apply_CA_eitc(
      calculations_df  = calculations_df,
      state_eitc_lookup = state_eitc_lookup
    )
    calculations_df <- calculations_df %>%
      dplyr::mutate(state_refundable_credits = state_refundable_credits + credit_ca_eitc)
  }
  
  if ("special_ca_yctc" %in% state_credits$calculation_method) {
    calculations_df <- apply_CA_yctc(
      calculations_df      = calculations_df,
      tax_state_credits_df = state_credits
    )
    calculations_df <- calculations_df %>%
      dplyr::mutate(state_refundable_credits = state_refundable_credits + credit_young_child_tax_credit)
  }
  
  if ("special_wa_wftc" %in% state_credits$calculation_method) {
    calculations_df <- apply_state_eitc_style_credit(
      calculations_df  = calculations_df,
      state_eitc_params = state_eitc_params
    )
    calculations_df <- calculations_df %>%
      dplyr::mutate(state_refundable_credits = state_refundable_credits + credit_wftc)
  }
  
  # Child and Dependent Care Credit (state CDCTC) — delegated regardless of whether
  # its rows use "special_" method names, since detection is now variable_name-based.
  if ("child_dependent_care" %in% state_credits$variable_name) {
    calculations_df <- calculate_state_cdctc_credit(
      calculations_df      = calculations_df,
      tax_state_credits_df = state_credits
    )
    
    cdctc_refundable <- unique(
      state_credits %>%
        dplyr::filter(variable_name == "child_dependent_care") %>%
        dplyr::pull(refundable)
    )
    
    if (length(cdctc_refundable) == 1L && cdctc_refundable == 1L) {
      calculations_df <- calculations_df %>%
        dplyr::mutate(
          state_refundable_credits =
            state_refundable_credits + dplyr::coalesce(state_cdctc_credit, 0)
        )
    } else {
      calculations_df <- calculations_df %>%
        dplyr::mutate(
          state_nonrefundable_credits =
            state_nonrefundable_credits + dplyr::coalesce(state_cdctc_credit, 0)
        )
    }
  }
  
  # Special-case overrides (IA combined credit cap rule)
  calculations_df <- apply_IA_credit_max_rule(calculations_df, state)
  
  expected_cols <- if (length(credit_vars) == 0L) character(0) else paste0("credit_", tolower(credit_vars))
  missing <- setdiff(expected_cols, names(calculations_df))
  if (length(missing) > 0) {
    warning(glue::glue(
      "State '{state}' is missing the following credit columns in the final calculations_df: ",
      "{paste(missing, collapse = ', ')}"
    ))
  }
  
  if (debug) {
    keep <- c("starting_income", "state_nonrefundable_credits", "state_refundable_credits",
              grep("^credit_", names(calculations_df), value = TRUE))
    print(calculations_df %>% dplyr::select(dplyr::all_of(keep)) %>% utils::head(10))
  }
  
  calculations_df
}


# ---------- STATE INCOME TAX FINAL -----------------------------------

#' Calculate Final State Income Tax
#'
#' Applies non-refundable then refundable state credits to `state_cumulative_tax`
#' to derive final state tax liability, mirroring the credit-ordering logic of
#' [calculate_final_federal_income_tax()].
#'
#' @param calculations_df Dataframe with state_cumulative_tax,
#'   state_nonrefundable_credits, and state_refundable_credits columns
#' @return Dataframe with state_nonrefundable_credit_applied,
#'   state_tax_after_nonrefundable, state_tax_liability_with_refund, and
#'   final_state_income_tax columns added
calculate_final_state_income_tax <- function(calculations_df) {
  calculations_df %>%
    dplyr::mutate(
      # Nonrefundable credits cannot reduce tax below zero.
      state_nonrefundable_credit_applied = pmin(state_nonrefundable_credits, state_cumulative_tax),
      state_tax_after_nonrefundable      = pmax(state_cumulative_tax - state_nonrefundable_credit_applied, 0),
      # Refundable credits may produce a negative net liability (refund-like effect).
      state_tax_liability_with_refund    = state_tax_after_nonrefundable - state_refundable_credits,
      final_state_income_tax             = pmax(state_tax_liability_with_refund, 0)
    )
}