# Copyright 2019 Battelle Memorial Institute; see the LICENSE file.

#' module_gcameurope_L241.en_newtech_nonco2
#'
#' Produce emission coefficient tables for model input tables related to new energy technology.
#'
#' @param command API command to execute
#' @param ... other optional parameters, depending on command
#' @return Depends on \code{command}: either a vector of required inputs,
#' a vector of output names, or (if \code{command} is "MAKE") all
#' the generated outputs: \code{L241.nonco2_tech_coeff_EUR}, \code{L241.nonco2_max_reduction_EUR}, \code{L241.nonco2_steepness_EUR}. The corresponding file in the
#' original data system was \code{L241.en_newtech_nonco2.R} (emissions level2).
#' @details Generate input tables of non-CO2 emission coefficients.
#' @importFrom assertthat assert_that
#' @importFrom dplyr bind_rows filter left_join mutate right_join select
#' @importFrom tidyr unite
#' @author KD August 2017
module_gcameurope_L241.en_newtech_nonco2 <- function(command, ...) {
  if(command == driver.DECLARE_INPUTS) {
    return(c(FILE = "common/GCAM_region_names",
             FILE = "emissions/A_regions",
             FILE = "energy/A_regions",
             FILE = "emissions/A41.tech_coeff",
             FILE = "gcam-europe/A51.max_reduction_EUR",
             FILE = "gcam-europe/A51.steepness_EUR",
             # the following files to be able to map in the input.name to
             # use for the input-driver
             FILE = "energy/A22.globaltech_input_driver",
             FILE = "energy/A23.globaltech_input_driver",
             FILE = "energy/A25.globaltech_input_driver",
             FILE = "energy/A26.globaltech_input_driver",
             FILE = "emissions/A41.H2_globaltech_input_driver",
             "L111.nonghg_tgej_R_en_S_F_Yh_infered_combEF_AP_EUR",
             "L112.ghg_tgej_R_en_S_F_Yh_infered_combEF_AP_EUR",
             "L201.en_pol_emissions_EUR",
             "L201.nonghg_max_reduction_EUR",
             "L201.nonghg_steepness_EUR",
             "L223.GlobalTechEff_elec"))
  } else if(command == driver.DECLARE_OUTPUTS) {
    return(c("L241.nonco2_tech_coeff_EUR",
             "L241.OutputEmissCoeff_elec_EUR",
             "L241.nonco2_max_reduction_EUR",
             "L241.nonco2_steepness_EUR"))
  } else if(command == driver.MAKE) {

    all_data <- list(...)[[1]]

    # Load required inputs
    GCAM_region_names <- get_data(all_data, "common/GCAM_region_names") %>% filter_regions_europe()
    Emiss_A_regions <- get_data(all_data, "emissions/A_regions") %>% filter_regions_europe()
    En_A_regions <- get_data(all_data, "energy/A_regions") %>% filter_regions_europe()
    A41.tech_coeff <- get_data(all_data, "emissions/A41.tech_coeff")
    A51.max_reduction_EUR <- get_data(all_data, "gcam-europe/A51.max_reduction_EUR")
    A51.steepness_EUR <- get_data(all_data, "gcam-europe/A51.steepness_EUR")

    L111.nonghg_tgej_R_en_S_F_Yh_infered_combEF_AP_EUR <- get_data(all_data, "L111.nonghg_tgej_R_en_S_F_Yh_infered_combEF_AP_EUR")
    L112.ghg_tgej_R_en_S_F_Yh_infered_combEF_AP_EUR <- get_data(all_data, "L112.ghg_tgej_R_en_S_F_Yh_infered_combEF_AP_EUR")
    L201.en_pol_emissions_EUR <- get_data(all_data, "L201.en_pol_emissions_EUR", strip_attributes = TRUE)
    L201.nonghg_max_reduction_EUR <- get_data(all_data, "L201.nonghg_max_reduction_EUR", strip_attributes = TRUE)
    L201.nonghg_steepness_EUR <- get_data(all_data, "L201.nonghg_steepness_EUR", strip_attributes = TRUE)
    L223.GlobalTechEff_elec <- get_data(all_data, "L223.GlobalTechEff_elec")

    year <- value <- GCAM_region_ID <- supplysector <- subsector <- stub.technology <- Non.CO2 <-
      exception <- exception_tech <- may.be.historic <- region <- sector_tech_id <- region_eth <-
      input.name <- ethanol <- region_bio <- biodiesel <- emiss.coeff <- technology <- efficiency <- NULL  # silence package check notes

    # make a complete mapping to be able to look up with sector + subsector + tech the
    # input name to use for an input-driver
    bind_rows(
      get_data(all_data, "energy/A22.globaltech_input_driver"),
      get_data(all_data, "energy/A23.globaltech_input_driver"),
      get_data(all_data, "energy/A25.globaltech_input_driver"),
      get_data(all_data, "energy/A26.globaltech_input_driver"),
      get_data(all_data, "emissions/A41.H2_globaltech_input_driver")
    ) %>%
      rename(stub.technology = technology) ->
      EnTechInputMap

    # ===================================================
    # Assign new technology emission factors to all GCAM regions
    # for nonco2 emissions.
    A41.tech_coeff %>%
      gather(Non.CO2, emiss.coeff, -supplysector, -subsector, -stub.technology, -exception, -exception_tech, -may.be.historic) %>%
      repeat_add_columns(tibble(region = GCAM_region_names[["region"]])) ->
      L241.nonco2_tech_coeff_EUR

    # Select the most recent CO emission coefficients for the technologies with exceptions.
    L111.nonghg_tgej_R_en_S_F_Yh_infered_combEF_AP_EUR %>%
      left_join_error_no_match(GCAM_region_names, by = "GCAM_region_ID") %>%
      filter(year == max(year), Non.CO2 == "CO") ->
      L241.co_tgej_R_en_S_F_fy

    # Combine the new technology emission factors and the CO emission coefficients into a single data frame.
    L241.nonco2_tech_coeff_EUR %>%
      select(-emiss.coeff) %>%
      filter(exception == "CO", Non.CO2 == "CO") %>%
      # Use left_join here to pass the time shift test.
      left_join(select(L241.co_tgej_R_en_S_F_fy, -subsector),
                by = c("region", "Non.CO2", "supplysector", "exception_tech" = "stub.technology")) %>%
      select(-GCAM_region_ID, -year) %>%
      rename(emiss.coeff = value) ->
      L241.co_tech_coeff_except

    # Now select the CH4 emission coefficients for technologies with exceptions.
    L112.ghg_tgej_R_en_S_F_Yh_infered_combEF_AP_EUR %>%
      left_join_error_no_match(GCAM_region_names, by = "GCAM_region_ID") %>%
      filter(year == max(year), Non.CO2 == "CH4") ->
      L241.ch4_tgej_R_en_S_F_fy

    # Combine the CH4 emission coefficients for technologies with exceptions into
    # a single data frame.
    L241.nonco2_tech_coeff_EUR %>%
      select(-emiss.coeff) %>%
      filter(exception == "CH4", Non.CO2 == "CH4") %>%
      # Use left_join here to pass the time shift test.
      left_join(select(L241.ch4_tgej_R_en_S_F_fy, value, region, Non.CO2, stub.technology),
                by = c("region", "Non.CO2", "exception_tech" = "stub.technology")) %>%
      rename(emiss.coeff = value) ->
      L241.ch4_tech_coeff_except

    # Now replace the missing with the CO and CH4 emission coefficients for
    # technologies with expectations and select for future years.
    L241.nonco2_tech_coeff_EUR %>%
      filter(!is.na(emiss.coeff)) %>%
      bind_rows(L241.co_tech_coeff_except, L241.ch4_tech_coeff_except) %>%
      mutate(year = min(MODEL_FUTURE_YEARS)) %>%
      select(region, supplysector, subsector, stub.technology, year, Non.CO2, emiss.coeff) ->
      L241.nonco2_tech_coeff_EUR

    # Emission reduction from energy technologies.
    #
    # Assign the assumed emissions reduction from energy technologies to all regions.
    A51.max_reduction_EUR %>%
      gather(Non.CO2, value, -supplysector, -subsector, -stub.technology) %>%
      repeat_add_columns(tibble(region = GCAM_region_names[["region"]])) ->
      L241.max_reduction

    # Select the future years from the new technologies emission coefficients
    # data frame.
    L241.nonco2_tech_coeff_EUR %>%
      select(region, supplysector, subsector, stub.technology, Non.CO2) %>%
      mutate(year = min(MODEL_FUTURE_YEARS),
             ctrl.name = "GDP_control") ->
      L241.nonco2_max_reduction_EUR

    # Combine the max emission reduction coefficients and future new technology
    # emission coefficients into one data frame.
    L241.nonco2_max_reduction_EUR %>%
      right_join(select(L241.max_reduction, value, region, supplysector, subsector, stub.technology, Non.CO2),
                 by = c("region", "supplysector", "subsector", "stub.technology", "Non.CO2")) %>%
      na.omit ->
      L241.nonco2_max_reduction_EUR


    # Steepness of emission reduction
    #
    # Assign the steepness of emission reduction based on energy technologies to all regions.
    A51.steepness_EUR %>%
      gather(Non.CO2, value, -supplysector, -subsector, -stub.technology) %>%
      repeat_add_columns(tibble(region = GCAM_region_names[["region"]])) ->
      L241.steepness

    # Select closest future max reduction emission coefficients.
    L241.nonco2_max_reduction_EUR %>%
      select(region, supplysector, subsector, stub.technology, Non.CO2, year) %>%
      filter(year == min(MODEL_FUTURE_YEARS)) %>%
      mutate(ctrl.name = "GDP_control") ->
      L241.nonco2_steepness_EUR

    # Combine closet future max reduction emission coefficients with the assumed steepness
    # of emission reductions into one data frame.
    L241.steepness %>%
      select(steepness = value, region, supplysector, subsector, stub.technology, Non.CO2) %>%
      # Use left_join here because we expect there to be NAs.
      left_join(L241.nonco2_steepness_EUR, by = c("region", "supplysector", "subsector",  "stub.technology", "Non.CO2")) %>%
      na.omit ->
      L241.nonco2_steepness_EUR

    # Rename SO2 to regional SO2.
    L241.nonco2_tech_coeff_EUR <- rename_SO2(L241.nonco2_tech_coeff_EUR, Emiss_A_regions, FALSE)
    L241.nonco2_max_reduction_EUR <- rename_SO2(L241.nonco2_max_reduction_EUR, Emiss_A_regions, FALSE)
    L241.nonco2_steepness_EUR <- rename_SO2(L241.nonco2_steepness_EUR, Emiss_A_regions, FALSE)


    # TODO: better way to handle this, probably these technologies should pull from historical data
    # Ensure only regions that have first gen biofuels get read in
    # See GitHub issue #650

    # Not all of the regions started using the new technologies, "newtech", at the same time,
    # some regions started using them in historical years whereas other regions started
    # using them in future years. For the regions that may have been using these
    # technologies in historical years replace the first model base year with the maybe
    # historical value to include the historical "newtech" nonco2 parameters in the historical data.
    #
    # First create a list of data frame of region, supply sector, technology and may.be.historic. This
    # data frame will be used to determine which "newtech" nonco2 parameters should start in historical
    # years.

    A41.tech_coeff %>%
      select(supplysector, subsector, stub.technology, may.be.historic) %>%
      na.omit %>%
      unite(sector_tech_id, supplysector, subsector, stub.technology, remove = FALSE) ->
      L241.maybe_historic

    # Start the new technology emission coefficients for the technologies & reigons that may be have
    # used in historical years in the first model base year.
    L241.nonco2_tech_coeff_EUR %>%
      unite(sector_tech_id, supplysector, subsector, stub.technology, remove = FALSE) %>%
      mutate(year = replace(year, sector_tech_id %in% L241.maybe_historic$sector_tech_id, min(MODEL_BASE_YEARS))) %>%
      select(-sector_tech_id) ->
      L241.nonco2_tech_coeff_EUR

    # Start the max emission reduction for the technologies & reigons that may be have
    # used in historical years in the first model base year.
    L241.nonco2_max_reduction_EUR %>%
      unite(sector_tech_id, supplysector, subsector, stub.technology, remove = FALSE) %>%
      mutate(year = replace(year, sector_tech_id %in% L241.maybe_historic$sector_tech_id, min(MODEL_BASE_YEARS))) %>%
      select(-sector_tech_id) ->
      L241.nonco2_max_reduction_EUR

    # Start the steepness of emission reduction coefficients for the technologies & reigons that may be have
    # used in historical years in the first model base year.
    L241.nonco2_steepness_EUR %>%
      unite(sector_tech_id, supplysector, subsector, stub.technology, remove = FALSE) %>%
      mutate(year = replace(year, sector_tech_id %in% L241.maybe_historic$sector_tech_id, min(MODEL_BASE_YEARS))) %>%
      select(-sector_tech_id) ->
      L241.nonco2_steepness_EUR

    # Create a vector of the first generation biofuel technologies this vector will be used to
    # remove non-applicable first-genbio technologies from the data frames.
    L241.firstgenbio_techs <- c("corn ethanol", "sugarbeet ethanol", "sugar cane ethanol", "biodiesel")

    # Create region ethanol type and region biodiesel type identifiers from the
    # region-specific assumptions in the energy system. These identifiers will be
    # used to remove non-applicable first-genbio technologies.
    En_A_regions %>%
      unite(col = region_eth, region, ethanol, sep = "~", remove = FALSE) %>%
      unite(col = region_bio, region, biodiesel, sep = "~") ->
      En_A_regions_biofuels

    # Create a list of the region biofuel identifiers from the pervious step.
    region_biofuels <- c(En_A_regions_biofuels$region_eth, En_A_regions_biofuels$region_bio)

    # Now remove the non-applicable first-genbio technologies from the data frames.
    L241.nonco2_tech_coeff_EUR %>%
      unite(region_bio, region, stub.technology, sep = "~", remove = FALSE) %>%
      filter(!stub.technology %in% L241.firstgenbio_techs | region_bio %in% region_biofuels) %>%
      select(-region_bio) %>%
      left_join_error_no_match(EnTechInputMap, by = c("supplysector", "subsector", "stub.technology")) ->
      L241.nonco2_tech_coeff_EUR

    # Convert electricity to use output-driver instead.  We do this, despite the addional hoops, because it makes it
    # easier to swap out a different structure for electricity which requires pass-through technologies such as to
    # add cooling technologies
    # L241.OutputEmissCoeff_elec_EUR: we need to be careful with the processing here as we need to adjust the input coef
    # according to the fuel IO-ceofficient which will change over time.  We can get that data from L223.GlobalTechEff_elec
    L241.nonco2_tech_coeff_EUR %>%
      filter(supplysector == "electricity") %>%
      left_join_error_no_match(L223.GlobalTechEff_elec,
                               by = c("supplysector" = "sector.name",
                                      "subsector" = "subsector.name",
                                      "stub.technology" = "technology",
                                      "year")) %>%
      mutate(emiss.coeff = round(emiss.coeff / efficiency, emissions.DIGITS_EMISS_COEF)) %>%
      select(LEVEL2_DATA_NAMES[["OutputEmissCoeff"]]) ->
      L241.OutputEmissCoeff_elec_replace.outliers_EUR
    L241.nonco2_tech_coeff_replace.outliers_EUR <- filter(L241.nonco2_tech_coeff_EUR, supplysector != "electricity")

    L241.nonco2_max_reduction_EUR %>%
      unite(region_bio, region, stub.technology, sep = "~", remove = FALSE) %>%
      filter(!stub.technology %in% L241.firstgenbio_techs | region_bio %in% region_biofuels) %>%
      select(-region_bio) %>%
      rename(max.reduction = value) ->
      L241.nonco2_max_reduction_EUR

    L241.nonco2_steepness_EUR %>%
      unite(region_bio, region, stub.technology, sep = "~", remove = FALSE) %>%
      filter(!stub.technology %in% L241.firstgenbio_techs | region_bio %in% region_biofuels) %>%
      select(-region_bio) ->
      L241.nonco2_steepness_EUR

    ## Replace outlier EFs with the global median
    # SO2 is "regional" (SO2_1, SO2_2, etc.). For this pollutant, we find the median by SO2 grouping rather than globally
    # In the future, this can be refined to use a global SO2 median.
    # list columns to group by (emission factor medians will based on this grouping)
    to_group <- c( "year", "Non.CO2", "supplysector", "subsector", "stub.technology" )
    # list columns to keep in final table
    names <- c( "region", "Non.CO2", "year", "supplysector", "subsector", "stub.technology", "emiss.coeff")
    # Name of column containing emission factors
    ef_col_name <- "emiss.coeff"
    L241.OutputEmissCoeff_elec_EUR <- replace_outlier_EFs(L241.OutputEmissCoeff_elec_replace.outliers_EUR, to_group, names, ef_col_name)

    # SO2 is "regional" (SO2_1, SO2_2, etc.). For this pollutant, we find the median by SO2 grouping rather than globally
    # In the future, this can be refined to use a global SO2 median.
    # list columns to group by (emission factor medians will based on this grouping)
    to_group <- c( "year", "Non.CO2", "supplysector", "subsector", "stub.technology" )
    # list columns to keep in final table
    names <- c( "region", "Non.CO2", "year", "supplysector", "subsector", "stub.technology", "emiss.coeff", "input.name")
    # Name of column containing emission factors
    ef_col_name <- "emiss.coeff"
    L241.nonco2_tech_coeff_EUR <- replace_outlier_EFs(L241.nonco2_tech_coeff_replace.outliers_EUR, to_group, names, ef_col_name)

    # Hybrid ships do not operate in the base years, so they have no calibrated emissions. They burn the same fuel
    # as the Liquids ships: use the final base year emission factors and the GDP controls of the Liquids ships.
    # The outliers of these factors are already replaced in L111 and L112, so the rows are added after replace_outlier_EFs.
    # all_energy_emissions_EUR.xml carries them; the SSP factors of L251 are only read in the SSP emission scenarios.
    SHIP_SUBSECTORS <- c("Domestic Ship", "International Ship")

    L201.en_pol_emissions_EUR %>%
      filter(subsector %in% SHIP_SUBSECTORS, stub.technology == "Liquids") %>%
      distinct(supplysector, subsector, stub.technology, input.name) ->
      L241.ship_input_name

    bind_rows(L111.nonghg_tgej_R_en_S_F_Yh_infered_combEF_AP_EUR,
              L112.ghg_tgej_R_en_S_F_Yh_infered_combEF_AP_EUR) %>%
      filter(subsector %in% SHIP_SUBSECTORS, stub.technology == "Liquids",
             year == MODEL_FINAL_BASE_YEAR, value > 0) %>%
      left_join_error_no_match(GCAM_region_names, by = "GCAM_region_ID") %>%
      left_join_error_no_match(L241.ship_input_name, by = c("supplysector", "subsector", "stub.technology")) %>%
      mutate(stub.technology = "Hybrid Liquids",
             year = min(MODEL_FUTURE_YEARS),
             emiss.coeff = signif(value, emissions.DIGITS_EMISSIONS)) %>%
      select(region, Non.CO2, year, supplysector, subsector, stub.technology, emiss.coeff, input.name) %>%
      rename_SO2(Emiss_A_regions, FALSE) ->
      L241.hybrid_ship_coeff

    # Only the gases with an emission factor get a control: GCAM stops when a gas has a control but no driver
    # (countries without domestic ships).
    copy_ship_control <- function(ctrl) {
      ctrl %>%
        filter(subsector %in% SHIP_SUBSECTORS, stub.technology == "Liquids") %>%
        mutate(stub.technology = "Hybrid Liquids",
               year = min(MODEL_FUTURE_YEARS)) %>%
        semi_join(L241.hybrid_ship_coeff,
                  by = c("region", "supplysector", "subsector", "stub.technology", "year", "Non.CO2"))
    }

    L241.nonco2_tech_coeff_EUR <- bind_rows(L241.nonco2_tech_coeff_EUR, L241.hybrid_ship_coeff)
    L241.nonco2_max_reduction_EUR <- copy_ship_control(L201.nonghg_max_reduction_EUR) %>%
      select(one_of(names(L241.nonco2_max_reduction_EUR))) %>%
      bind_rows(L241.nonco2_max_reduction_EUR, .)
    L241.nonco2_steepness_EUR <- copy_ship_control(L201.nonghg_steepness_EUR) %>%
      select(one_of(names(L241.nonco2_steepness_EUR))) %>%
      bind_rows(L241.nonco2_steepness_EUR, .)

    # ===================================================

    # Produce outputs
    L241.nonco2_tech_coeff_EUR %>%
      add_title("Non-CO2 new technology emission coefficients by supply sector") %>%
      add_units("NA") %>%
      add_comments("Combine historical and expect emission coefficients for non-CO2 emissions for new energy technologies") %>%
      add_legacy_name("L241.nonco2_tech_coeff_EUR") %>%
      add_precursors("common/GCAM_region_names", "emissions/A_regions",
                     "energy/A_regions",
                     "emissions/A41.tech_coeff",
                     "energy/A22.globaltech_input_driver",
                     "energy/A23.globaltech_input_driver",
                     "energy/A25.globaltech_input_driver",
                     "energy/A26.globaltech_input_driver",
                     "emissions/A41.H2_globaltech_input_driver",
                     "L111.nonghg_tgej_R_en_S_F_Yh_infered_combEF_AP_EUR",
                     "L112.ghg_tgej_R_en_S_F_Yh_infered_combEF_AP_EUR",
                     "L201.en_pol_emissions_EUR")  ->
      L241.nonco2_tech_coeff_EUR

    L241.OutputEmissCoeff_elec_EUR %>%
      add_title("Non-CO2 new technology emission coefficients for the electricity sector") %>%
      add_units("NA") %>%
      add_comments("Combine historical and expect emission coefficients for non-CO2 emissions for new energy technologies") %>%
      add_comments("We've seperated electricity out to be driven by output-driver so we") %>%
      add_comments("more easily re-configure the strucutre of the sector to swap in cooling") %>%
      add_comments("technology choice which is implemented with pass-through sector/tech") %>%
      add_precursors("common/GCAM_region_names", "emissions/A_regions",
                     "energy/A_regions",
                     "L111.nonghg_tgej_R_en_S_F_Yh_infered_combEF_AP_EUR",
                     "L112.ghg_tgej_R_en_S_F_Yh_infered_combEF_AP_EUR",
                     "L223.GlobalTechEff_elec") ->
      L241.OutputEmissCoeff_elec_EUR

    L241.nonco2_max_reduction_EUR %>%
      add_title("Max reduction of non-CO2 emissions by supply sector") %>%
      add_units("NA") %>%
      add_comments("Pass through may be historic values into the non CO2 max reduction emission coefficients") %>%
      add_legacy_name("L241.nonghg_max_reduction") %>%
      add_precursors("common/GCAM_region_names", "emissions/A_regions",
                     "energy/A_regions",
                     "emissions/A41.tech_coeff",
                     "gcam-europe/A51.max_reduction_EUR",
                     "gcam-europe/A51.steepness_EUR",
                     "L111.nonghg_tgej_R_en_S_F_Yh_infered_combEF_AP_EUR",
                     "L112.ghg_tgej_R_en_S_F_Yh_infered_combEF_AP_EUR",
                     "L201.nonghg_max_reduction_EUR")  ->
      L241.nonco2_max_reduction_EUR

    L241.nonco2_steepness_EUR %>%
      add_title("Steepness of emissions reduction by supply sector for non CO2 emissions") %>%
      add_units("percentage") %>%
      add_comments("Pass through may be historic values into the non CO2 steepness emission coefficients") %>%
      add_legacy_name("L241.nonco2_steepness_EUR") %>%
      add_precursors("common/GCAM_region_names", "emissions/A_regions",
                     "energy/A_regions",
                     "emissions/A41.tech_coeff",
                     "gcam-europe/A51.max_reduction_EUR",
                     "gcam-europe/A51.steepness_EUR",
                     "L111.nonghg_tgej_R_en_S_F_Yh_infered_combEF_AP_EUR",
                     "L112.ghg_tgej_R_en_S_F_Yh_infered_combEF_AP_EUR",
                     "L201.nonghg_steepness_EUR")  ->
      L241.nonco2_steepness_EUR

    return_data(L241.nonco2_tech_coeff_EUR, L241.OutputEmissCoeff_elec_EUR,
                L241.nonco2_max_reduction_EUR, L241.nonco2_steepness_EUR)
  } else {
    stop("Unknown command")
  }
}
