# Copyright 2019 Battelle Memorial Institute; see the LICENSE file.

#' module_policy_L300.elasticity
#'
#' Produce new final energy elasticities
#'
#'
#' @param command API command to execute
#' @param ... other optional parameters, depending on command
#' @return Depends on \code{command}: either a vector of required inputs,
#' a vector of output names, or (if \code{command} is "MAKE") all
#' the generated outputs: \code{L344.bld_shell}
#' @importFrom assertthat assert_that
#' @importFrom dplyr bind_rows distinct filter if_else left_join mutate select
#' @author RLH April 20123
module_policy_L300.elasticity <- function(command, ...) {
  INDUSTRY_INCELAS <- c("L2321.IncomeElasticity_cement_Scen",
                        "L2323.IncomeElasticity_iron_steel_Scen",
                        "L2324.IncomeElasticity_Off_road_Scen",
                        "L2325.IncomeElasticity_chemical_Scen",
                        "L2326.IncomeElasticity_aluminum_Scen",
                        "L2327.IncomeElasticity_paper_Scen",
                        "L232.IncomeElasticity_ind_Scen")

  MODULE_INPUTS <- c(FILE = "policy/A_elasticity",
                     FILE = "policy/mappings/market_region_mappings",
                     "L254.IncomeElasticity_trn",
                     "L254.PriceElasticity_trn",
                     "L254.PerCapitaBased_trn",
                     "L254.IncomeElasticity_trn_EUR",
                     "L254.PriceElasticity_trn_EUR",
                     "L254.PerCapitaBased_trn_EUR",
                     INDUSTRY_INCELAS)

  MODULE_OUTPUTS <- c("L300.elasticity_income",
                      "L300.elasticity_price",
                      "L300.PerCapitaBased_trn")
  if(command == driver.DECLARE_INPUTS) {
    return(MODULE_INPUTS)
  } else if(command == driver.DECLARE_OUTPUTS) {
    return(MODULE_OUTPUTS)
  } else if(command == driver.MAKE) {

    all_data <- list(...)[[1]]

    # Load required inputs ----------------------
    get_data_list(all_data, MODULE_INPUTS)
    A_elasticity <- A_elasticity %>%
      mutate(xml = if_else(grepl(".xml", xml), xml, paste0(xml, ".xml"))) %>%
      expand_by_region(market_region_mappings)

    L254.PerCapitaBased_trn <- replace_with_eurostat(L254.PerCapitaBased_trn, L254.PerCapitaBased_trn_EUR)

    L254.IncomeElasticity_trn <- replace_with_eurostat(L254.IncomeElasticity_trn, L254.IncomeElasticity_trn_EUR) %>%
      tidyr::pivot_longer(income.elasticity, names_to = "elasticity.type")
    L254.PriceElasticity_trn <- replace_with_eurostat(L254.PriceElasticity_trn, L254.PriceElasticity_trn_EUR)  %>%
      tidyr::pivot_longer(price.elasticity, names_to = "elasticity.type")


    L300.all_incelas <- bind_rows(L254.IncomeElasticity_trn, L254.PriceElasticity_trn)

    # Load all industry incelas -------------------------------
    for (nm in INDUSTRY_INCELAS){
      tmp <- get_data(all_data, nm) %>%
        tidyr::pivot_longer(
          income.elasticity,
          names_to = "elasticity.type"
        ) %>%
        rename(sce = scenario)

      L300.all_incelas <- bind_rows(L300.all_incelas, tmp)
    }
    L300.all_incelas <- L300.all_incelas %>%
      select(-GCAM_REGION_ID)

    # Convert to long format and interpolate any missing years -------------------
    if (any(is.na(A_elasticity$SSP))){
      L300.elasticity_noSSP <- A_elasticity %>%
        filter(is.na(SSP)) %>%
        select(-SSP) %>%
        gather_years() %>%
        # Drop empty/missing years specified in CSV (e.g. 2055-2100)
        filter(!is.na(value)) %>%
        group_by(xml, region, energy.final.demand, elasticity.type) %>%
        # Only interpolate intermediate missing 5-year steps between min and max provided years
        complete(year = seq(min(year), max(year), 5)) %>%
        # Workaround if a group only has 1 year
        mutate(value_NA = as.numeric(approx_fun(year, value))) %>%
        ungroup() %>%
        mutate(value = if_else(!is.na(value_NA), value_NA, value)) %>%
        select(-value_NA) %>%
        # Ensure no NAs remain before downstream processing
        filter(!is.na(value))
    } else {
      L300.elasticity_noSSP <- tibble(
        xml = character(),
        region = character(),
        energy.final.demand = character(),
        elasticity.type = character(),
        year = numeric(),
        value = numeric()
      )
    }

    if (any(!is.na(A_elasticity$SSP))){
      L300.elasticity_SSP <- A_elasticity %>%
        filter(!is.na(SSP)) %>%
        mutate(SSP = toupper(SSP)) %>%
        select(xml, region,  energy.final.demand, elasticity.type, SSP) %>%
        gcamdata::repeat_add_columns(tibble(year = MODEL_FUTURE_YEARS)) %>%
        left_join_error_no_match(L300.all_incelas, by = c("region", "energy.final.demand", "elasticity.type", "year", "SSP" = "sce")) %>%
        select(-SSP)

    }else { L300.elasticity_SSP <- tibble(xml = character(), region = character(), energy.final.demand = character(),
                                            elasticity.type = character(), year = numeric(), value = numeric())}

    L300.elasticity <- bind_rows(L300.elasticity_noSSP, L300.elasticity_SSP)

    L300.PerCapitaBased_trn <- L254.PerCapitaBased_trn %>%
      semi_join(L300.elasticity, by = c("region", "energy.final.demand")) %>%
      # shouldn't matter which sce we choose, since they are all the same
      distinct(region, energy.final.demand, perCapitaBased) %>%
      # add in xml name
      left_join_error_no_match(distinct(L300.elasticity, region, xml, energy.final.demand), by = c("region", "energy.final.demand"))

    # Outputs --------------------------

    L300.elasticity %>%
      filter(elasticity.type == "income.elasticity") %>%
      tidyr::pivot_wider(names_from = elasticity.type, values_from = value) %>%
      add_title("income elasticity overwrite", overwrite = T) %>%
      add_units("Unitless") %>%
      add_precursors("policy/A_elasticity",
                     "L254.IncomeElasticity_trn") ->
        L300.elasticity_income

    L300.elasticity %>%
      filter(elasticity.type == "price.elasticity") %>%
      tidyr::pivot_wider(names_from = elasticity.type, values_from = value) %>%
      add_title("price elasticity overwrite", overwrite = T) %>%
      add_units("Unitless") %>%
      add_precursors("policy/A_elasticity",
                     "L254.PriceElasticity_trn") ->
      L300.elasticity_price

    L300.PerCapitaBased_trn  %>%
      add_title("elasticity per-capita based", overwrite = T) %>%
      add_units("Unitless") %>%
      add_precursors("policy/A_elasticity",
                     "L254.PerCapitaBased_trn") ->
      L300.PerCapitaBased_trn


    return_data(MODULE_OUTPUTS)
  } else {
    stop("Unknown command")
  }
}
