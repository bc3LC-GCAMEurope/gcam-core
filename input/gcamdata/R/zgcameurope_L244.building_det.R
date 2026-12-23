# Copyright 2019 Battelle Memorial Institute; see the LICENSE file.

#' module_gcameurope_L244.building_det
#'
#' Creates level2 data for the building sector.
#'
#' @param command API command to execute
#' @param ... other optional parameters, depending on command
#' @return Depends on \code{command}: either a vector of required inputs,
#' a vector of output names, or (if \code{command} is "MAKE") all
#' the generated outputs: \code{L244.SubregionalShares_EUR},
#' \code{L244.PriceExp_IntGains_EUR}, \code{L244.Floorspace_EUR}, \code{L244.DemandFunction_serv_EUR},
#' \code{L244.DemandFunction_flsp_EUR}, \code{L244.Satiation_flsp_EUR}, \code{L244.SatiationAdder_EUR}, \code{L244.ThermalBaseService_EUR}, \code{L244.GenericBaseService_EUR},
#'\code{L244.ThermalServiceSatiation_EUR}, \code{L244.GenericServiceSatiation_EUR}, \code{L244.Intgains_scalar_EUR}, \code{L244.ShellConductance_bld_EUR},
#' \code{L244.Supplysector_bld_EUR}, \code{L244.FinalEnergyKeyword_bld_EUR}, \code{L244.SubsectorShrwt_bld_EUR}, \code{L244.SubsectorShrwtFllt_bld_EUR}, \code{L244.SubsectorInterp_bld_EUR},
#' \code{L244.SubsectorInterpTo_bld_EUR}, \code{L244.SubsectorLogit_bld_EUR}, \code{L244.FuelPrefElast_bld_EUR}, \code{L244.StubTech_bld_EUR}, \code{L244.StubTechEff_bld_EUR},
#' \code{L244.StubTechCalInput_bld_EUR}, \code{L244.StubTechIntGainOutputRatio_EUR}, \code{L244.GlobalTechShrwt_bld_EUR}, \code{L244.PrimaryRenewKeyword_bld_EUR},
#' \code{L244.GlobalTechCost_bld_EUR}, \code{L244.GlobalTechSCurve_bld_EUR}, \code{L244.GlobalTechProfitShutdown_bld_EUR}, \code{L244.GlobalTechLifetime_bld_EUR},
#' \code{L244.DeleteGenericService_EUR}, \code{L244.DeleteThermalService_EUR} and \code{L244.GompFnParam_EUR}, \code{L244.Satiation_impedance_EUR},
#' \code{L244.GenericServiceImpedance_EUR}, \code{L244.GenericServiceAdder_EUR}, \code{L244.ThermalServiceImpedance_EUR}, \code{L244.ThermalServiceAdder_EUR}
#' \code{L244.GenericTradFuelParams_EUR}, \code{L244.ThermalTradFuelParams_EUR}, \code{L244.GenericServiceCoef_EUR},\code{L244.ThermalServiceCoef_EUR},
#' \code{L244.GenericShares_EUR}, \code{L244.ThermalShares_EUR},\code{L244.GenericServicePrice_EUR}, \code{L244.ThermalServicePrice_EUR},
#' \code{L244.GenericBaseDens_EUR}, \code{L244.ThermalBaseDens_EUR}, \code{L244.HDDCDD_constdd_no_GCM_EUR}
#' \code{L244.HDDCDD_A2_CCSM3x_EUR}, \code{L244.HDDCDD_A2_HadCM3_EUR}, \code{L244.HDDCDD_B1_CCSM3x_EUR}, \code{L244.HDDCDD_B1_HadCM3_EUR}
#' The corresponding file in the original data system was \code{L244.building_det.R} (energy level2).
#' @details Creates level2 data for the building sector.
#' @importFrom assertthat assert_that
#' @importFrom dplyr bind_rows distinct filter if_else group_by left_join mutate select semi_join summarise
#' @importFrom tidyr complete gather nesting unite
#' @author RLH September 2017

module_gcameurope_L244.building_det <- function(command, ...) {
  MODULE_INPUTS <- c(
    FILE = "common/GCAM_region_names",
    FILE = "common/GCAM32_to_EU",
    FILE = "gcam-europe/calibrated_techs_bld_det_EUR",
    FILE = "gcam-europe/A44.globaltech_keyword_EUR",
    FILE = "gcam-europe/A44.globaltech_retirement_EUR",
    FILE = "gcam-europe/A44.cost_efficiency_EUR",
    FILE = "energy/A_regions",
    FILE = "gcam-europe/A44.sector_EUR",
    FILE = "gcam-europe/A44.subsector_interp_EUR",
    FILE = "gcam-europe/A44.subsector_interp_heatpump_EUR",
    FILE = "gcam-europe/A44.subsector_logit_EUR",
    FILE = "gcam-europe/A44.subsector_shrwt_EUR",
    FILE = "gcam-europe/A44.fuelprefElasticity_EUR",
    FILE = "gcam-europe/A44.globaltech_shrwt_EUR",
    FILE = "gcam-europe/A44.globaltech_interp_EUR",
    FILE = "gcam-europe/A44.gcam_consumer_EUR",
    FILE = "gcam-europe/A44.demandFn_serv_EUR",
    FILE = "gcam-europe/A44.demandFn_flsp_EUR",
    FILE = "gcam-europe/A44.internal_gains_EUR",
    FILE = "energy/A44.satiation_flsp",
    FILE = "gcam-europe/A44.demand_satiation_mult_EUR",
    FILE = "gcam-europe/mappings/hh_items_techs_map",
    "L144.flsp_bm2_R_res_Yh_EUR",
    "L144.flsp_bm2_R_comm_Yh_EUR",
    "L144.base_service_EJ_serv_EUR",
    "L144.base_service_EJ_serv_fuel_EUR",
    "L144.base_service_EJ_serv_hh_EUR",
    "L144.base_service_EJ_serv_fuel_hh_EUR",
    "L144.in_EJ_R_bld_serv_F_Yh_EUR",
    "L144.in_EJ_R_bld_serv_tech_F_Yh_EUR",
    "L144.in_EJ_R_bld_serv_tech_F_Yh_hh_EUR",
    "L144.end_use_eff_EUR",
    "L144.shell_eff_R_Y_EUR",
    "L144.NEcost_75USDGJ_EUR",
    "L144.internal_gains_EUR",
    "L143.HDDCDD_scen_R_Y_EUR",
    "L101.Pop_thous_R_Yh",
    "L102.pcgdp_thous90USD_Scen_R_Y",
    "L106.income_distributions",
    "L144.flsp_param_EUR",
    "L144.hab_land_flsp_fin_EUR",
    "L144.prices_bld_EUR",
    "L244.GlobalTechShrwt_bld",
    "L244.GlobalTechCost_bld",
    "L244.GlobalTechTrackCapital_bld")
  MODULE_OUTPUTS <- c(
    "L244.SubregionalShares_EUR",
    "L244.PriceExp_IntGains_EUR",
    "L244.Floorspace_EUR",
    "L244.DemandFunction_serv_EUR",
    "L244.DemandFunction_flsp_EUR",
    "L244.Satiation_flsp_EUR",
    "L244.SatiationAdder_EUR",
    "L244.ThermalBaseService_EUR",
    "L244.GenericBaseService_EUR",
    "L244.ThermalServiceSatiation_EUR",
    "L244.GenericServiceSatiation_EUR",
    "L244.Intgains_scalar_EUR",
    "L244.ShellConductance_bld_EUR",
    "L244.Supplysector_bld_EUR",
    "L244.FinalEnergyKeyword_bld_EUR",
    "L244.SubsectorShrwt_bld_EUR",
    "L244.SubsectorShrwtFllt_bld_EUR",
    "L244.SubsectorInterp_bld_EUR",
    "L244.SubsectorInterpTo_bld_EUR",
    "L244.SubsectorLogit_bld_EUR",
    "L244.FuelPrefElast_bld_EUR",
    "L244.StubTech_bld_EUR",
    "L244.StubTechEff_bld_EUR",
    "L244.StubTechCalInput_bld_EUR",
    "L244.StubTechIntGainOutputRatio_EUR",
    "L244.GlobalTechShrwt_bld_EUR",
    "L244.GlobalTechInterp_bld_EUR",
    "L244.PrimaryRenewKeyword_bld_EUR",
    "L244.GlobalTechCost_bld_EUR",
    "L244.GlobalTechTrackCapital_bld_EUR",
    "L244.GlobalTechSCurve_bld_EUR",
    "L244.GlobalTechProfitShutdown_bld_EUR",
    "L244.GlobalTechLifetime_bld_EUR",
    "L244.DeleteGenericService_EUR",
    "L244.DeleteThermalService_EUR",
    "L244.HDDCDD_A2_CCSM3x_EUR",
    "L244.HDDCDD_A2_HadCM3_EUR",
    "L244.HDDCDD_B1_CCSM3x_EUR",
    "L244.HDDCDD_B1_HadCM3_EUR",
    "L244.HDDCDD_constdd_no_GCM_EUR",
    "L244.GompFnParam_EUR",
    "L244.Satiation_impedance_EUR",
    "L244.GenericServiceImpedance_EUR",
    "L244.GenericServiceAdder_EUR",
    "L244.ThermalServiceImpedance_EUR",
    "L244.ThermalServiceAdder_EUR",
    "L244.ThermalServiceCoef_EUR",
    "L244.GenericServiceCoef_EUR",
    "L244.GenericTradFuelParams_EUR",
    "L244.ThermalTradFuelParams_EUR",
    "L244.GenericShares_EUR",
    "L244.ThermalShares_EUR",
    "L244.GenericServicePrice_EUR",
    "L244.ThermalServicePrice_EUR",
    "L244.GenericBaseDens_EUR",
    "L244.ThermalBaseDens_EUR")
  if(command == driver.DECLARE_INPUTS) {
    return(MODULE_INPUTS)
  } else if(command == driver.DECLARE_OUTPUTS) {
    return(MODULE_OUTPUTS)
  } else if(command == driver.MAKE) {

    # Silence package checks
    building.service.input <- calibrated.value <-  comm <- degree.days <- floorspace_bm2 <- gcam.consumer <-
      internal.gains.market.name <- internal.gains.output.ratio <- multiplier <- nodeInput <- pcFlsp_mm2 <-
      pcFlsp_mm2_fby <- pcGDP_thous90USD <- pop_thous <- region <- region.class <- resid <- satiation.adder <-
      satiation.level <- scalar_mult <- sector <- service <- service.per.flsp <- share.weight <- shell.conductance <-
      subs.share.weight <- subsector <- supplysector <- technology <- thermal.building.service.input <- to.value <-
      value <- year <- year.fillout <- GCM <- NEcostPerService <- SRES <- base.building.size <-
      base.service <- building.node.input <- . <- GCAM_region_ID <- scenario <- L244.HDDCDD_A2_CCSM3x_EUR <-
      L244.HDDCDD_A2_HadCM3_EUR <- L244.HDDCDD_B1_CCSM3x_EUR <- L244.HDDCDD_B1_HadCM3_EUR <- L244.HDDCDD_constdd_no_GCM_EUR <- NULL


    all_data <- list(...)[[1]]

    # Load required inputs
    get_data_list(all_data, MODULE_INPUTS, strip_attributes = TRUE)

    GCAM_region_names <- filter_regions_europe(GCAM_region_names)
    A_regions <- filter_regions_europe(A_regions)
    A44.globaltech_shrwt_EUR <- gather_years(A44.globaltech_shrwt_EUR)
    L143.HDDCDD_scen_R_Y_EUR <-filter_regions_europe(L143.HDDCDD_scen_R_Y_EUR, region_ID_mapping = GCAM_region_names)
    L101.Pop_thous_R_Yh_EUR <- filter_regions_europe(L101.Pop_thous_R_Yh, region_ID_mapping = GCAM_region_names)
    L102.pcgdp_thous90USD_Scen_R_Y_EUR <- filter_regions_europe(L102.pcgdp_thous90USD_Scen_R_Y, region_ID_mapping = GCAM_region_names)
    L106.income_shares <- L106.income_distributions %>% filter_regions_europe()
    n_groups <- length(unique(L106.income_shares$gcam.consumer))


    # Add a deflator for harmonizing GDPpc with prices
    def9075<-gdp_deflator(1990, 1975)

    # Check income shares are correct for all regions
    check_income_shares <- L106.income_shares %>%
      group_by(region, year) %>%
      mutate(share_agg = sum(subregional.income.share)) %>%
      ungroup()
    if(abs((sum(check_income_shares$share_agg) / nrow(check_income_shares)) - 1) > 0.01){
      warning("Income shares not correctly assigned: subregional income shares do not add up to 1")
    }

    # ===================================================
    # Adjust gcam.consumer file to add the multiple consumers combining the raw file with multiple consumer information
    A44.gcam_consumer_EUR<-A44.gcam_consumer_EUR %>%
      filter(gcam.consumer == "resid EUR") %>%
      repeat_add_columns(tibble(group=unique(L106.income_shares$gcam.consumer))) %>%
      unite(gcam.consumer, c(gcam.consumer,group),sep="_") %>%
      bind_rows(A44.gcam_consumer_EUR %>% filter(gcam.consumer == "comm EUR"))


    # Create the final dataset with subregional population and income shares
    L244.SubregionalShares_EUR <- L106.income_shares %>%
      rename(pop.year.fillout = year) %>%
      mutate(inc.year.fillout = pop.year.fillout,
             gcam.consumer = paste0("resid EUR_", gcam.consumer)) %>%
      # bind commercial subregional population and income shares (currently not used, set to 1)
      bind_rows(write_to_all_regions(A44.gcam_consumer_EUR, LEVEL2_DATA_NAMES[["DeleteConsumer"]],
                                     GCAM_region_names = GCAM_region_names) %>%
                  filter(gcam.consumer == "comm EUR") %>%
                  repeat_add_columns(tibble(pop.year.fillout=MODEL_YEARS)) %>%
                  mutate(inc.year.fillout = pop.year.fillout,
                         subregional.population.share = 1,
                         subregional.income.share = 1))

    # Create a similar dataframe with all historical years
    # Used to create the historical subregional GDPpc dataframe
    L244.SubregionalShares_allhist <- L244.SubregionalShares_EUR %>%
      filter(pop.year.fillout <= MODEL_FINAL_BASE_YEAR) %>%
      select(-inc.year.fillout) %>%
      complete(nesting(region, gcam.consumer), pop.year.fillout = c(pop.year.fillout, HISTORICAL_YEARS)) %>%
      group_by(region, gcam.consumer) %>%
      mutate(subregional.population.share = approx_fun(pop.year.fillout, subregional.population.share, rule = 2),
             subregional.income.share = approx_fun(pop.year.fillout, subregional.income.share, rule = 1),
             subregional.income.share = approx_fun(pop.year.fillout, subregional.income.share, rule = 2)) %>%
      ungroup() %>%
      mutate(inc.year.fillout = pop.year.fillout)


    # ===================================================
    # Using subregional population and income shares, create datasets with subregional population and per capita income for all GCAM regions:
    # Subregional population per region, year and consumer group
    L101.Pop_thous_R_Yh_gr <- L101.Pop_thous_R_Yh_EUR %>%
      left_join_error_no_match(GCAM_region_names, by = "GCAM_region_ID") %>%
      rename(pop_thous = value) %>%
      repeat_add_columns(tibble(gcam.consumer=paste0("resid EUR_",unique(L106.income_shares$gcam.consumer)))) %>%
      mutate(pop_thous = pop_thous*(1/n_groups)) %>%
      bind_rows(L101.Pop_thous_R_Yh_EUR %>%
                  left_join_error_no_match(A_regions %>% select(region,GCAM_region_ID),by="GCAM_region_ID") %>%
                  mutate(gcam.consumer = "comm EUR") %>%
                  rename(pop_thous = value) %>%
                  filter(year %in% HISTORICAL_YEARS))

    # Subregional per capita income per region, year and consumer group
    L102.pcgdp_thous90USD_Scen_R_Y_gr <- L102.pcgdp_thous90USD_Scen_R_Y_EUR %>%
      left_join_error_no_match(GCAM_region_names, by = "GCAM_region_ID") %>%
      rename(pcGDP_thous90USD = value) %>%
      filter(year %in% HISTORICAL_YEARS) %>%
      left_join_error_no_match(L101.Pop_thous_R_Yh_EUR, by=c("GCAM_region_ID","year")) %>%
      rename(pop_thous = value) %>%
      mutate(gdp = pcGDP_thous90USD * 1E3 * pop_thous * 1E3) %>%
      repeat_add_columns(tibble(gcam.consumer=paste0("resid EUR_",unique(L106.income_shares$gcam.consumer)))) %>%
      mutate(pop_thous = pop_thous * (1/n_groups)) %>%
      left_join_error_no_match(L244.SubregionalShares_allhist %>%
                                 select(-subregional.population.share,-pop.year.fillout) %>%
                                 rename(year = inc.year.fillout)
                               , by=c("region","gcam.consumer","year")) %>%
      mutate(gdp_gr = gdp *subregional.income.share,
             gdp_pc=(gdp_gr/1E3) / (pop_thous*1E3)) %>%
      select(-pcGDP_thous90USD) %>%
      rename(pcGDP_thous90USD = gdp_pc) %>%
      select(scenario,GCAM_region_ID,region,gcam.consumer,year,pcGDP_thous90USD) %>%
      # add commercial
      bind_rows(L102.pcgdp_thous90USD_Scen_R_Y_EUR %>%
                  left_join_error_no_match(A_regions %>% select(region,GCAM_region_ID),by="GCAM_region_ID") %>%
                  mutate(gcam.consumer = "comm EUR") %>%
                  rename(pcGDP_thous90USD = value) %>%
                  filter(year %in% HISTORICAL_YEARS))

    # ===================================================
    # Demand function: Need some dataframes to specify floorspace and building energy demand for different gcam.consumers (resid/comm)
    # Demand for floorspace:L244.DemandFunction_flsp_EUR
    L244.DemandFunction_flsp_EUR <- write_to_all_regions(A44.demandFn_flsp_EUR, LEVEL2_DATA_NAMES[["DemandFunction_flsp"]],
                                                         GCAM_region_names = GCAM_region_names) %>%
      filter(gcam.consumer == "resid EUR") %>%
      repeat_add_columns(tibble(group=unique(L106.income_shares$gcam.consumer))) %>%
      unite(gcam.consumer, c(gcam.consumer,group),sep="_") %>%
      bind_rows(write_to_all_regions(A44.demandFn_flsp_EUR, LEVEL2_DATA_NAMES[["DemandFunction_flsp"]],
                                     GCAM_region_names = GCAM_region_names) %>% filter(gcam.consumer == "comm EUR"))

    # Demand for building energy:L244.DemandFunction_serv_EUR
    L244.DemandFunction_serv_EUR <- write_to_all_regions(A44.demandFn_serv_EUR, LEVEL2_DATA_NAMES[["DemandFunction_serv"]],
                                                         GCAM_region_names = GCAM_region_names) %>%
      filter(gcam.consumer == "resid EUR") %>%
      repeat_add_columns(tibble(group=unique(L106.income_shares$gcam.consumer))) %>%
      unite(gcam.consumer, c(gcam.consumer,group),sep="_") %>%
      bind_rows(write_to_all_regions(A44.demandFn_serv_EUR, LEVEL2_DATA_NAMES[["DemandFunction_serv"]],
                                     GCAM_region_names = GCAM_region_names) %>% filter(gcam.consumer == "comm EUR"))


    # Also need a price exponent on floorspace and naming of internal gains trial markets
    L244.PriceExp_IntGains_EUR <- write_to_all_regions(A44.gcam_consumer_EUR, LEVEL2_DATA_NAMES[["PriceExp_IntGains"]],
                                                       GCAM_region_names = GCAM_region_names)

    # ===================================================
    # ===================================================
    # FLOORSPACE

    # 1- Residential floorspace

    # Filter residential gcam.consumer table
    A44.gcam_consumer_resid <- A44.gcam_consumer_EUR %>%
      filter(grepl("resid", gcam.consumer))


    # Using the parameters estimated in module LA144.building_det_flsp, calculate the "estimated" residential floorspace
    # These estimations will be used for calibration and for the calculation of the regional bias adder (bias-adjust-parameter) in those regions with observed historical data
    L244.Floorspace_resid_est <- L144.flsp_param_EUR %>%
      repeat_add_columns(tibble(gcam.consumer=paste0("resid EUR_",unique(L106.income_shares$gcam.consumer)))) %>%
      left_join_error_no_match(GCAM_region_names, by="region") %>%
      repeat_add_columns(tibble(year=HISTORICAL_YEARS)) %>%
      left_join_error_no_match(L102.pcgdp_thous90USD_Scen_R_Y_gr %>% filter(scenario == socioeconomics.BASE_GDP_SCENARIO), by=c("GCAM_region_ID","year","gcam.consumer","region")) %>%
      rename(gdp_pc = pcGDP_thous90USD) %>%
      left_join_error_no_match(L101.Pop_thous_R_Yh_gr, by=c("GCAM_region_ID","year","gcam.consumer","region")) %>%
      mutate(flsp_pc_est = (`unadjust.satiation` + (-`land.density.param`*log(tot_dens))) * exp(-`b.param`
                                                                                                * exp(-`income.param` * log(gdp_pc)))) %>%
      mutate(flsp_est = flsp_pc_est * 1E-9 * pop_thous * 1E3) %>%
      # Manually adjust South Africa (error in data)
      mutate(flsp_est = if_else(region == "South Africa" & gcam.consumer == "resid EUR_d1" & year == 1990, 0.024192971, flsp_est),
             flsp_pc_est = if_else(region == "South Africa" & gcam.consumer == "resid EUR_d1" & year == 1990, 6.733353, flsp_pc_est))


    # Calculate the regional bias adder as the difference between observed (L144.flsp_bm2_R_res_Yh_EUR) and estimated (L244.Floorspace_resid_est) data
    # Allocate the adder equally across multiple consumers
    L244.Floorspace_resid_adder <- L244.Floorspace_resid_est %>%
      group_by(region,year) %>%
      summarise(flsp_est = sum(flsp_est)) %>%
      ungroup() %>%
      left_join_error_no_match(GCAM_region_names, by="region") %>%
      left_join_error_no_match(L144.flsp_bm2_R_res_Yh_EUR, by = c("year","GCAM_region_ID")) %>%
      mutate(bias.adder = (value-flsp_est)/n_groups) %>%
      select(GCAM_region_ID,year,region,bias.adder) %>%
      repeat_add_columns(tibble(gcam.consumer=paste0("resid EUR_",unique(L106.income_shares$gcam.consumer))))

    # Combine observed data with the bias adder to obtain historical residential floorspace (BM2)
    L244.Floorspace_resid <- L244.Floorspace_resid_est %>%
      select(region, gcam.consumer, year, flsp_est) %>%
      left_join_error_no_match(L244.Floorspace_resid_adder, by = c("region", "gcam.consumer","year")) %>%
      mutate(base.building.size = flsp_est + bias.adder,
             nodeInput = "resid EUR",
             building.node.input = "resid_building") %>%
      select(region, gcam.consumer, nodeInput, building.node.input, year, base.building.size)


    # Get base per capita floorspace, which is used in future residential floorspace estimation (adjustment to avoid "destruction of buildings")
    # This is added to the final table that gathers all the parameters for the Gompertz function (L244.GompFnParam_EUR)
    L244.Base_pcFlsp<-L244.Floorspace_resid %>%
      filter(year == MODEL_FINAL_BASE_YEAR) %>%
      left_join_error_no_match(L101.Pop_thous_R_Yh_gr, by = c("region", "gcam.consumer", "year")) %>%
      mutate(base.pcFlsp = (base.building.size * 1E9) / (pop_thous * 1E3)) %>%
      select(-base.building.size,-pop_thous)

    # Also need the regional bias adder per capita in the final calibration year to keep it to future periods
    # This is added to the final table that gathers all the parameters for the Gompertz function (L244.GompFnParam_EUR)
    L244.Flsp_BiasAdder<-L244.Floorspace_resid_est %>%
      filter(year == MODEL_FINAL_BASE_YEAR) %>%
      group_by(GCAM_region_ID,region,year) %>%
      summarise(flsp_est=sum(flsp_est)) %>%
      ungroup() %>%
      left_join_error_no_match(L144.flsp_bm2_R_res_Yh_EUR, by = c("GCAM_region_ID", "year")) %>%
      mutate(bm2_adder = round(value- flsp_est,9)) %>%
      select(-value,-flsp_est) %>%
      left_join_error_no_match(L101.Pop_thous_R_Yh_EUR, by = c("GCAM_region_ID", "year")) %>%
      rename(pop_thous = value) %>%
      mutate(bias.adjust.param = (bm2_adder*1E9)/(pop_thous*1E3))

    # The following table puts together all the parameters that will be used in the estimation of future residential floorspace. Multiplier applied for adjusting to EU trends.
    L244.GompFnParam_EUR<-L144.flsp_param_EUR %>%
      repeat_add_columns(tibble(gcam.consumer=paste0("resid EUR_",unique(L106.income_shares$gcam.consumer)))) %>%
      left_join_error_no_match(GCAM_region_names, by="region") %>%
      mutate(year=MODEL_FINAL_BASE_YEAR) %>%
      left_join_error_no_match(L244.Base_pcFlsp, by = c("region", "gcam.consumer", "GCAM_region_ID", "year")) %>%
      left_join_error_no_match(L244.Flsp_BiasAdder, by = c("region", "GCAM_region_ID", "year")) %>%
      mutate(nodeInput = "resid EUR",
             building.node.input = "resid_building") %>%
      mutate(income.param = income.param * 0.65) %>%
      select(LEVEL2_DATA_NAMES[["GompFnParam"]])

    #----------------------------------------------------------------------
    # 2- Commercial floorspace

    # Filter commercial gcam.consumer table
    A44.gcam_consumer_comm <- A44.gcam_consumer_EUR %>%
      filter(grepl("comm EUR", A44.gcam_consumer_EUR$gcam.consumer))

    # Format L144.flsp_bm2_R_comm_Yh_EUR (commercial floorspace)
    L244.Floorspace_comm <- L144.flsp_bm2_R_comm_Yh_EUR %>%
      mutate(base.building.size = round(value, energy.DIGITS_FLOORSPACE)) %>%
      select(-value) %>%
      left_join_error_no_match(GCAM_region_names, by = "GCAM_region_ID") %>%
      mutate(gcam.consumer = A44.gcam_consumer_comm$gcam.consumer,
             nodeInput = A44.gcam_consumer_comm$nodeInput,
             building.node.input = A44.gcam_consumer_comm$building.node.input) %>%
      select(region, gcam.consumer, nodeInput, building.node.input, year, base.building.size)

    #-------------
    # NOTE: Combine residential and commercial floorspace to produce a dataset with "total" floorspace (L244.Floorspace_EUR)
    L244.Floorspace_EUR <- bind_rows(L244.Floorspace_resid, L244.Floorspace_comm) %>%
      filter(year %in% MODEL_BASE_YEARS) %>%
      mutate(base.building.size = round(base.building.size,energy.DIGITS_FLOORSPACE))

    #-------------

    # Commercial floorspace uses the satiation demand function, so the following code estimates the satiation level, impedance, and adder, required for the satiation function.
    # Different satiation levels assumed for different regions, classified in "region classes"
    L244.Satiation_flsp_class <- A44.satiation_flsp %>%
      tidyr::gather(sector, value, comm) %>%
      # Converting from square meters per capita to million square meters per capita
      mutate(satiation.level = value * CONV_THOUS_BIL) %>%
      select(-value) %>%
      mutate(sector = paste(sector, "EUR"))

    # Based on these classes, write the satiation level for all GCAM regions
    L244.Satiation_flsp_EUR <- write_to_all_regions(A44.gcam_consumer_comm, c("region", "gcam.consumer", "nodeInput", "building.node.input"), # replace with LEVEL2_DATA_NAMES[["BldNodes]]
                                                    GCAM_region_names = GCAM_region_names) %>%
      # Match in the region class, and use this to then match in the satiation floorspace
      left_join_error_no_match(A_regions %>% select(region, region.class),
                               by = "region") %>%
      left_join_error_no_match(L244.Satiation_flsp_class, by = c("region.class", "gcam.consumer" = "sector")) %>%
      select(LEVEL2_DATA_NAMES[["Satiation_flsp"]])


    #------------------------------------------------------
    # Calibrate satiation impedance (in the DS) per GCAM region.
    # sat_impedance = (-ln(2)/ln((satiation level - pcFlsp2015)/(satiation level - satiation adder))) * pcGDP2015

    L144.Satiation_impedance_pre<-L244.Satiation_flsp_EUR %>%
      left_join_error_no_match(A_regions %>% select(GCAM_region_ID,region),by="region") %>%
      mutate(year = MODEL_FINAL_BASE_YEAR) %>%
      # Add base floorspace
      left_join_error_no_match(L244.Floorspace_EUR,by=c("region","gcam.consumer","nodeInput","building.node.input","year")) %>%
      rename(flsp_bm2 = base.building.size) %>%
      group_by(GCAM_region_ID,region,year,nodeInput,building.node.input) %>%
      summarise(satiation.level = mean(satiation.level),
                flsp_bm2 = sum(flsp_bm2)) %>%
      ungroup() %>%
      # Add population to calculate floorspace per capita
      left_join_error_no_match(L101.Pop_thous_R_Yh_EUR, by=c("GCAM_region_ID","year")) %>%
      rename(pop_thous = value) %>%
      mutate(flsp_pc = (flsp_bm2*1E9) / (pop_thous*1E3)) %>%
      # Add GDPpc
      left_join_error_no_match(L102.pcgdp_thous90USD_Scen_R_Y_EUR %>% filter(scenario == socioeconomics.BASE_GDP_SCENARIO),
                               by=c("GCAM_region_ID","year")) %>%
      rename(pcGDP_thous90USD = value) %>%
      # Change units satiation level
      mutate(satiation.level = satiation.level * 1E6) %>%
      # Calculate satiation impedance
      mutate(`satiation-impedance` = (-log(2)/log((satiation.level - flsp_pc) / (satiation.level))) * pcGDP_thous90USD) %>%
      mutate(`satiation-impedance`= round(`satiation-impedance`,energy.DIGITS_SATIATION_IMPEDANCE)) %>%
      select(region,nodeInput,building.node.input,`satiation-impedance`)


    L244.Satiation_impedance_EUR<-L144.Satiation_impedance_pre %>%
      mutate(gcam.consumer = nodeInput) %>%
      select(LEVEL2_DATA_NAMES[["SatiationImpedance"]])


    #------------------------------------------------------
    # Calibrate satiation adder (in the DS) per GCAM region
    # NOTE: The updated satiation adder it only acts as a "bias-correction" parameter to allow the model calibrate 2015,
    # by capturing the difference between the observed and the estimated values
    # At this point, with a single representative consumer in the commercial sector, the adder is going to be zero,
    # but this structure allows a future implementation of multiple consumers in the commercial sector

    # First, check that at region level observed and estimated floorspace match in 2021: (satiation adder should be equal to zero)
    L244.SatiationAdder_checkReg<- L244.Satiation_flsp_EUR %>%
      mutate(satiation.level = satiation.level * 1E6) %>%
      left_join_error_no_match(L244.Satiation_impedance_EUR,by = c("region", "gcam.consumer", "nodeInput", "building.node.input")) %>%
      # aggregate to region level
      group_by(region,nodeInput,building.node.input) %>%
      summarise(satiation.level = mean(satiation.level),
                `satiation-impedance`= mean(`satiation-impedance`)) %>%
      ungroup() %>%
      mutate(year = MODEL_FINAL_BASE_YEAR) %>%
      left_join_error_no_match(A_regions %>% select(GCAM_region_ID,region),by = "region") %>%
      left_join_error_no_match(bind_rows(L144.flsp_bm2_R_res_Yh_EUR %>% mutate(nodeInput = "resid EUR"),
                                         L144.flsp_bm2_R_comm_Yh_EUR %>% mutate(nodeInput = "comm EUR")),
                               by=c("GCAM_region_ID","year","nodeInput")) %>%
      rename(observed_flsp_bm2 = value) %>%
      left_join_error_no_match(L101.Pop_thous_R_Yh_EUR, by = c("year", "GCAM_region_ID")) %>%
      rename(pop_thous = value) %>%
      mutate(observed_pcflsp = observed_flsp_bm2*1E9 / (pop_thous*1E3)) %>%
      left_join_error_no_match(L102.pcgdp_thous90USD_Scen_R_Y_EUR %>% filter(scenario == socioeconomics.BASE_GDP_SCENARIO),by = c("year", "GCAM_region_ID")) %>%
      rename(pcGDP_thous90USD = value) %>%
      mutate(est_pcflsp = satiation.level * (1-exp(-log(2)*pcGDP_thous90USD/`satiation-impedance`))) %>%
      mutate(satiation.adder = round(observed_pcflsp-est_pcflsp,2))

    # Print an error if any adder is not equal to zero
    if(any(abs(L244.SatiationAdder_checkReg$satiation.adder) > 0.05, na.rm = TRUE)){
      warning("Observed and estimated floorspace values do not match (satiation adder > 0.05)")
    }

    # Then, calculate the satiation adder
    L244.SatiationAdder_EUR<- L244.Satiation_flsp_EUR %>%
      mutate(satiation.level = satiation.level * 1E6) %>%
      left_join_error_no_match(L244.Satiation_impedance_EUR,by = c("region", "gcam.consumer", "nodeInput", "building.node.input")) %>%
      mutate(year = MODEL_FINAL_BASE_YEAR) %>%
      left_join_error_no_match(A_regions %>% select(GCAM_region_ID,region),by = "region") %>%
      left_join_error_no_match(L244.Floorspace_EUR,by=c("region","year","gcam.consumer", "nodeInput", "building.node.input")) %>%
      rename(observed_flsp_bm2 = base.building.size) %>%
      left_join_error_no_match(L101.Pop_thous_R_Yh_gr, by = c("year", "GCAM_region_ID","gcam.consumer","region")) %>%
      mutate(observed_pcflsp = observed_flsp_bm2*1E9 / (pop_thous*1E3)) %>%
      left_join_error_no_match(L102.pcgdp_thous90USD_Scen_R_Y_gr %>% filter(scenario == socioeconomics.BASE_GDP_SCENARIO),by = c("year", "GCAM_region_ID","region","gcam.consumer")) %>%
      mutate(est_pcflsp = satiation.level * (1-exp(-log(2)*pcGDP_thous90USD/`satiation-impedance`)),
             est_flsp_bm2 = (est_pcflsp*pop_thous*1E3) / 1E9) %>%
      group_by(region,nodeInput,building.node.input,year) %>%
      summarise(pop_thous = sum(pop_thous),
                est_flsp_bm2 = sum(est_flsp_bm2),
                observed_flsp_bm2 = sum(observed_flsp_bm2)) %>%
      ungroup() %>%
      left_join_error_no_match(A_regions %>% select(GCAM_region_ID,region),by="region") %>%
      left_join_error_no_match(L101.Pop_thous_R_Yh_EUR, by = c("year", "GCAM_region_ID")) %>%
      mutate(est_flsp_bm2 = round(est_flsp_bm2,3),
             observed_flsp_bm2 = round(observed_flsp_bm2,3)) %>%
      mutate(satiation.adder = ((observed_flsp_bm2-est_flsp_bm2)*1E9) / (pop_thous*1E3)) %>%
      select(region,nodeInput,building.node.input,year,satiation.adder) %>%
      mutate(satiation.adder = round(satiation.adder,energy.DIGITS_SATIATION_ADDER),
             gcam.consumer = nodeInput) %>%
      select(LEVEL2_DATA_NAMES[["SatiationAdder"]])


    # ===================================================
    # ===================================================
    # BUILDING ENERGY

    # First, separate the thermal from the generic services. Generic services will be assumed to produce
    # internal gain energy, so anything in the internal gains assumptions table will be assumed generic
    thermal_services <- grep('cooling|heating', unique(A44.sector_EUR$supplysector), value = TRUE)
    generic_services <- dplyr::setdiff(unique(A44.sector_EUR$supplysector), thermal_services)

    # Supplysectors (e.g. heating) need to be differentiated for each consumer group.
    # This makes that the fuel-technology mix for each service can vary across groups.
    # We create the "add.cg" ("add consumer groups") function to make this process automatic for the different files

    cons.groups<-unique(A44.gcam_consumer_resid$gcam.consumer)
    n.cons.groups<-as.numeric(length(unique(A44.gcam_consumer_resid$gcam.consumer)))

    add.cg<-function(df){

      df.res <- df %>% filter(grepl("resid", supplysector))
      df.comm <- df %>% filter(grepl("comm", supplysector))

      # prevent circularity: only add multiple consumers if the residential sector doesn't already have them
      if (!all(grepl(paste(sub("resid", "", cons.groups), collapse = "|"), df.res$supplysector))) {
        df <- df.res %>%
          repeat_add_columns(tibble::tibble(cons.groups)) %>%
          separate(cons.groups,c("sector","cons.groups"),sep="_") %>%
          unite(supplysector,c(supplysector,cons.groups), sep="_") %>%
          select(-sector) %>%
          bind_rows(df.comm)
      }

      return(df)
    }

    # Transform input data files (A44.*) in order to adjust to consumer groups
    A44.fuelprefElasticity_EUR<-add.cg(A44.fuelprefElasticity_EUR)

    A44.globaltech_shrwt_EUR<-add.cg(A44.globaltech_shrwt_EUR)
    A44.globaltech_interp_EUR<-add.cg(A44.globaltech_interp_EUR)
    A44.internal_gains_EUR<-add.cg(A44.internal_gains_EUR)
    A44.sector_EUR<-add.cg(A44.sector_EUR)
    A44.subsector_interp_EUR<-add.cg(A44.subsector_interp_EUR)
    A44.subsector_interp_heatpump_EUR<-add.cg(A44.subsector_interp_heatpump_EUR)
    A44.subsector_logit_EUR<-add.cg(A44.subsector_logit_EUR)
    A44.subsector_shrwt_EUR<-add.cg(A44.subsector_shrwt_EUR)

    # Adjust calibrated techs in a different file
    calibrated_techs_bld_det_adj<-calibrated_techs_bld_det_EUR %>%
      filter(grepl("resid",supplysector)) %>%
      repeat_add_columns(tibble::tibble(cons.groups)) %>%
      separate(cons.groups,c("adj","cons.groups"),sep = "_") %>%
      unite(supplysector,c(supplysector,cons.groups), sep = "_", remove = F) %>%
      mutate(gcam.consumer = paste0(gcam.consumer,"_",cons.groups)) %>%
      select(-adj,-cons.groups) %>%
      bind_rows(calibrated_techs_bld_det_EUR %>% filter(grepl("comm",supplysector)))


    #------------------------------------------------------
    # BASE SERVICE: L244.GenericBaseService_EUR and L244.ThermalBaseService_EUR - Base year output of buildings services (per unit floorspace)
    # First, generate L244.base_service, and filter only the model base years and change names as indicated in calibrated_techs_bld_det_EUR
    L244.base_service <- L144.base_service_EJ_serv_fuel_EUR %>%
      rename(base.service = value) %>%
      mutate(base.service = round(base.service, energy.DIGITS_CALOUTPUT)) %>%
      filter(year %in% MODEL_BASE_YEARS) %>%
      left_join_error_no_match(calibrated_techs_bld_det_EUR, by = c("sector", "service", "subsector", "technology")) %>%
      left_join_error_no_match(GCAM_region_names, by = "GCAM_region_ID") %>%
      group_by(region, gcam.consumer, nodeInput, building.node.input, building.service.input = supplysector, year) %>%
      summarise(base.service = sum(base.service)) %>%
      ungroup() %>%
      select(LEVEL2_DATA_NAMES[["BldNodes"]], building.service.input, year, base.service)

    # Separate thermal and generic services into separate tibbles
    L244.GenericBaseService_EUR <- L244.base_service %>%
      filter(building.service.input %in% generic_services) %>%
      complete(nesting(region,year), building.service.input = c(building.service.input, generic_services)) %>%
      mutate(gcam.consumer = if_else(grepl("resid",building.service.input),"resid EUR","comm EUR"),
             nodeInput = if_else(grepl("resid",building.service.input),"resid EUR","comm EUR"),
             building.node.input = if_else(grepl("resid",building.service.input),"resid_building","comm_building")) %>%
      replace_na(list(base.service=0)) %>%
      select(LEVEL2_DATA_NAMES[["GenericBaseService"]])

    L244.ThermalBaseService_EUR <- L244.base_service %>%
      filter(building.service.input %in% thermal_services) %>%
      rename(thermal.building.service.input = building.service.input) %>%
      complete(nesting(region,year), thermal.building.service.input = c(thermal.building.service.input, thermal_services)) %>%
      mutate(gcam.consumer = if_else(grepl("resid",thermal.building.service.input),"resid EUR","comm EUR"),
             nodeInput = if_else(grepl("resid",thermal.building.service.input),"resid EUR","comm EUR"),
             building.node.input = if_else(grepl("resid",thermal.building.service.input),"resid_building","comm_building")) %>%
      replace_na(list(base.service=0)) %>%
      select(LEVEL2_DATA_NAMES[["ThermalBaseService"]])



    #------------------------------------------------------
    # BASE SERVICE: with deciles info
    L244.base_service_hh <- L144.base_service_EJ_serv_fuel_hh_EUR %>%
      mutate(base.service = round(value, energy.DIGITS_CALOUTPUT+2)) %>%
      filter(year %in% MODEL_BASE_YEARS) %>%
      left_join_error_no_match(calibrated_techs_bld_det_EUR %>%
                                 select(-gcam.consumer), by = c("sector", "service", "subsector", "technology")) %>%
      left_join_error_no_match(GCAM_region_names, by = "GCAM_region_ID") %>%
      group_by(region, gcam.consumer, nodeInput, building.node.input, building.service.input = supplysector, year) %>%
      summarise(base.service = sum(base.service)) %>%
      ungroup() %>%
      select(LEVEL2_DATA_NAMES[["BldNodes"]], building.service.input, year, base.service)

    # Separate thermal and generic services into separate tibbles
    L244.GenericBaseService_hh_EUR_pre <- L244.base_service_hh %>%
      filter(building.service.input %in% generic_services) %>%
      group_by(gcam.consumer) %>%
      complete(nesting(region,year,nodeInput), building.service.input = c(building.service.input, generic_services)) %>%
      ungroup() %>%
      filter(!(
        (grepl('comm', nodeInput) & grepl('resid', building.service.input)) |
          (grepl('resid', nodeInput) & grepl('comm', building.service.input))
      )) %>%
      mutate(nodeInput = if_else(grepl("resid",building.service.input),"resid EUR","comm EUR"),
             building.node.input = if_else(grepl("resid",building.service.input),"resid_building","comm_building")) %>%
      replace_na(list(base.service=0)) %>%
      select(LEVEL2_DATA_NAMES[["GenericBaseService"]])

    L244.GenericBaseService_hh_EUR <- L244.GenericBaseService_hh_EUR_pre %>%
      filter(is.na(gcam.consumer)) %>%
      complete(nesting(region,nodeInput,building.node.input,building.service.input,base.service,year),
               gcam.consumer = paste0("resid EUR_d",1:10)) %>%
      filter(!is.na(gcam.consumer)) %>%
      bind_rows(L244.GenericBaseService_hh_EUR_pre %>%
                  filter(!is.na(gcam.consumer)))


    L244.ThermalBaseService_hh_EUR_pre <- L244.base_service_hh %>%
      filter(building.service.input %in% thermal_services) %>%
      rename(thermal.building.service.input = building.service.input) %>%
      complete(nesting(region,year,gcam.consumer,nodeInput), thermal.building.service.input = c(thermal.building.service.input, thermal_services)) %>%
      filter(!(
        (grepl('comm', nodeInput) & grepl('resid', thermal.building.service.input)) |
          (grepl('resid', nodeInput) & grepl('comm', thermal.building.service.input))
      )) %>%
      mutate(nodeInput = if_else(grepl("resid",thermal.building.service.input),"resid EUR","comm EUR"),
             building.node.input = if_else(grepl("resid",thermal.building.service.input),"resid_building","comm_building")) %>%
      replace_na(list(base.service=0)) %>%
      select(LEVEL2_DATA_NAMES[["ThermalBaseService"]])

    L244.ThermalBaseService_hh_EUR <- L244.ThermalBaseService_hh_EUR_pre %>%
      filter(is.na(gcam.consumer)) %>%
      complete(nesting(region,nodeInput,building.node.input,thermal.building.service.input,base.service,year),
               gcam.consumer = paste0("resid EUR_d",1:10)) %>%
      filter(!is.na(gcam.consumer)) %>%
      bind_rows(L244.ThermalBaseService_hh_EUR_pre %>%
                  filter(!is.na(gcam.consumer)))


    #------------------------------------------------------
    # L244.HDDCDD: Heating and cooling degree days by scenario
    L244.all_sres_gcm <- unique(L143.HDDCDD_scen_R_Y_EUR[c("SRES", "GCM")]) # These HDD/CDD scenarios are pretty old, should be updated eventually

    L244.HDDCDD_scen_R_Y <- L143.HDDCDD_scen_R_Y_EUR %>%
      left_join_error_no_match(GCAM_region_names, by = "GCAM_region_ID")

    # Let's make a climate normal (average climate conditions) for each region, using a selected interval of years
    # Don't want to just set one year, because we want average values for all regions
    L244.HDDCDD_normal_R_Y <- L244.HDDCDD_scen_R_Y %>%
      filter(year %in% energy.CLIMATE_NORMAL_YEARS,
             SRES == L244.all_sres_gcm$SRES[1],
             GCM == L244.all_sres_gcm$GCM[1]) %>%
      group_by(region, variable) %>%
      summarise(degree.days = mean(value)) %>%
      ungroup()

    # Subset the heating and cooling services, separately
    heating_services <- thermal_services[grepl("heating", thermal_services)]
    cooling_services <- thermal_services[grepl("cooling", thermal_services)]

    # Add HDDCDD for L244.ThermalBaseService_EUR categories and model years
    L244.HDDCDD_pre <- L244.ThermalBaseService_EUR %>%
      select(-year, -base.service) %>%
      distinct() %>%
      # Add model years
      repeat_add_columns(tibble(year = MODEL_YEARS)) %>%
      # Add SRES and GCM variables
      repeat_add_columns(L244.all_sres_gcm) %>%
      mutate(variable = if_else(thermal.building.service.input %in% heating_services, "HDD", "CDD")) %>%
      # Add HDD and CDD
      left_join_error_no_match(L244.HDDCDD_scen_R_Y, by = c("region", "SRES", "GCM", "variable", "year")) %>%
      mutate(degree.days = round(value, energy.DIGITS_HDDCDD)) %>%
      select(-variable, -value, -GCAM_region_ID) %>%
      # Join SRES and GCM so that we can split by unique ESM scenario
      unite(scenario, SRES, GCM) %>%
      # add consumer groups:
      filter(grepl("resid",gcam.consumer)) %>%
      repeat_add_columns(tibble(group=unique(L106.income_shares$gcam.consumer))) %>%
      unite(gcam.consumer, c(gcam.consumer,group),sep="_") %>%
      bind_rows(L244.ThermalBaseService_EUR %>%
                  select(-year, -base.service) %>%
                  distinct() %>%
                  # Add model years
                  repeat_add_columns(tibble(year = MODEL_YEARS)) %>%
                  # Add SRES and GCM variables
                  repeat_add_columns(L244.all_sres_gcm) %>%
                  mutate(variable = if_else(thermal.building.service.input %in% heating_services, "HDD", "CDD")) %>%
                  # Add HDD and CDD
                  left_join_error_no_match(L244.HDDCDD_scen_R_Y, by = c("region", "SRES", "GCM", "variable", "year")) %>%
                  mutate(degree.days = round(value, energy.DIGITS_HDDCDD)) %>%
                  select(-variable, -value, -GCAM_region_ID) %>%
                  # Join SRES and GCM so that we can split by unique ESM scenario
                  unite(scenario, SRES, GCM) %>%
                  filter(grepl("comm",gcam.consumer)))

    L244.HDDCDD_comm<-L244.HDDCDD_pre %>%
      filter(grepl("comm",gcam.consumer))

    L244.HDDCDD_res<-L244.HDDCDD_pre %>%
      filter(grepl("resid",gcam.consumer)) %>%
      separate(gcam.consumer, c("adj","group"), sep="_", remove = F) %>%
      unite(thermal.building.service.input, c("thermal.building.service.input","group"), sep = "_") %>%
      select(-adj)


    L244.HDDCDD<-bind_rows(L244.HDDCDD_res,L244.HDDCDD_comm) %>%
      split(.$scenario) %>%
      lapply(function(df) {
        select(df, -scenario) %>%
          add_units("Fahrenheit Degree Days") %>%
          add_comments("Degree days are from L143.HDDCDD_scen_R_Y_EUR") %>%
          add_precursors("L143.HDDCDD_scen_R_Y_EUR", "common/GCAM_region_names",
                         "gcam-europe/A44.internal_gains_EUR", "gcam-europe/A44.sector_EUR", "L144.base_service_EJ_serv_EUR",
                         "gcam-europe/calibrated_techs_bld_det_EUR")
      })

    # Assign each tibble in list
    for(i in names(L244.HDDCDD)) {
      assign(paste0("L244.HDDCDD_", i, "_EUR"), L244.HDDCDD[[i]] %>%
               add_title(paste0("Heating and cooling degree days: ", i)) %>%
               add_legacy_name(paste0("L244.HDDCDD_", i, "_EUR")))
    }

    #------------------------------------------------------
    # L244.GenericServiceSatiation_EUR: Satiation levels assumed for non-thermal building services
    # First, calculate the service output per unit floorspace in the DEU region
    L244.ServiceSatiation_DEU_pre <- L144.base_service_EJ_serv_fuel_EUR %>%
      filter(GCAM_region_ID == GCAM_region_names$GCAM_region_ID[GCAM_region_names$region == gcam.DEU_REGION]) %>%
      # Using left_join_keep_first_only b/c there are repeats and we only need to keep generic columns
      left_join_error_no_match(calibrated_techs_bld_det_EUR, by = c("sector", "service", "subsector", "technology")) %>%
      left_join_error_no_match(GCAM_region_names, by = "GCAM_region_ID") %>%
      group_by(region, sector, service, gcam.consumer, nodeInput, building.node.input, building.service.input = supplysector, year) %>%
      summarise(value = sum(value)) %>%
      ungroup() %>%
      left_join_error_no_match(A44.demand_satiation_mult_EUR %>%
                                 select(supplysector,agg.service) %>%
                                 rename(service=supplysector), by = "service") %>%
      group_by(region, sector, agg.service, year) %>%
      mutate(agg.value = sum(value)) %>%
      ungroup()

    # Floorspace should be matched in for a specified year, from the full floorspace table (i.e. not one that is subsetted to model base years)
    L144.flsp_bm2_R_res_Yh_EUR <- L144.flsp_bm2_R_res_Yh_EUR %>%
      mutate(gcam.consumer = "resid EUR") %>%
      left_join_error_no_match(GCAM_region_names, by = "GCAM_region_ID")

    L144.flsp_bm2_R_comm_Yh_EUR <- L144.flsp_bm2_R_comm_Yh_EUR %>%
      mutate(gcam.consumer = "comm EUR") %>%
      left_join_error_no_match(GCAM_region_names, by = "GCAM_region_ID")

    L244.flsp_bm2_R <- bind_rows(L144.flsp_bm2_R_res_Yh_EUR, L144.flsp_bm2_R_comm_Yh_EUR) %>%
      # Again, used to be energy.SATIATION_YEAR, changed to pass timeshift test
      filter(year == MODEL_FINAL_BASE_YEAR) %>%
      select(-year)

    L244.ServiceSatiation_DEU <- L244.ServiceSatiation_DEU_pre %>%
      left_join_error_no_match(L244.flsp_bm2_R %>%
                                 rename(floorspace_bm2 = value), by = c("region", "gcam.consumer")) %>%
      left_join_error_no_match(A44.demand_satiation_mult_EUR, by = c("building.service.input" = "supplysector","agg.service")) %>%
      group_by(region, sector, agg.service) %>%
      mutate(satiation.level = round(agg.value[year == max(HISTORICAL_YEARS)] * multiplier / floorspace_bm2, energy.DIGITS_CALOUTPUT)) %>%
      ungroup() %>%
      select(-multiplier)

    # Generic services: read these values to all regions because they're all the same
    L244.GenericServiceSatiation_EUR <- L244.ServiceSatiation_DEU %>%
      filter(building.service.input %in% generic_services) %>%
      select(-region, -GCAM_region_ID, -year, -value, -agg.value) %>%
      distinct() %>%
      write_to_all_regions(LEVEL2_DATA_NAMES[["GenericServiceSatiation"]], GCAM_region_names = GCAM_region_names)

    # Need to match in the floorspace into the base service table, divide to calculate the service demand
    # per unit floorspace in the final calibration year. This (increased slightly) is then the minimum satiation level that needs to be read in.
    L244.BS <- L244.GenericBaseService_EUR %>%
      left_join_error_no_match(L244.Floorspace_EUR %>%
                                 group_by(region, nodeInput,building.node.input,year) %>%
                                 summarise(base.building.size=sum(base.building.size)) %>%
                                 ungroup() %>%
                                 mutate(gcam.consumer= if_else(grepl("resid",nodeInput),"resid EUR","comm EUR"))
                               , by = c(LEVEL2_DATA_NAMES[["BldNodes"]], "year")) %>%
      mutate(service.per.flsp = base.service / base.building.size) %>%
      filter(year == MODEL_FINAL_BASE_YEAR) %>%
      select(LEVEL2_DATA_NAMES[["BldNodes"]], building.service.input, service.per.flsp)

    L244.GenericServiceSatiation2 <- L244.GenericServiceSatiation_EUR %>%
      # not all combinations so use left_join
      left_join(L244.BS, by = c(LEVEL2_DATA_NAMES[["BldNodes"]], "building.service.input")) %>%
      replace_na(list(service.per.flsp=0)) %>%
      filter(grepl("modern",building.service.input) | grepl("comm",building.service.input)) %>%
      bind_rows(L244.GenericServiceSatiation_EUR %>%
                  # not all combinations so use left_join
                  left_join(L244.BS, by = c(LEVEL2_DATA_NAMES[["BldNodes"]], "building.service.input")) %>%
                  replace_na(list(service.per.flsp=0)) %>%
                  filter(grepl("coal",building.service.input))%>%
                  filter(service.per.flsp != 0)) %>%
      mutate(satiation.level = pmax(satiation.level, service.per.flsp * 1.0001)) %>%
      # extend the satiation to non existing sectors:
      group_by(building.service.input) %>%
      mutate(satiation.level.adj = mean(satiation.level,na.rm=T)) %>%
      mutate(satiation.level= if_else(is.na(satiation.level),satiation.level.adj,satiation.level)) %>%
      select(-service.per.flsp,-satiation.level.adj)

    L244.GenericServiceSatiation_EUR <- L244.GenericServiceSatiation2

    # L244.ThermalServiceSatiation_EUR: Satiation levels assumed for thermal building services
    # Write DEU thermal satiation levels to all regions
    L244.ThermalServiceSatiation_EUR <- L244.ServiceSatiation_DEU %>%
      filter(building.service.input %in% thermal_services) %>%
      select(-region, -GCAM_region_ID, -value, -year,-agg.value) %>%
      distinct() %>%
      write_to_all_regions(LEVEL2_DATA_NAMES[["GenericServiceSatiation"]], GCAM_region_names = GCAM_region_names) %>%
      rename(thermal.building.service.input = building.service.input) %>%
      # Thermal service satiation is modified in each region according to the HDD/CDD ratio to the DEU in a given year
      mutate(variable = if_else(thermal.building.service.input %in% heating_services, "HDD", "CDD")) %>%
      left_join_error_no_match(L244.HDDCDD_normal_R_Y, by = c("region", "variable")) %>%
      group_by(gcam.consumer, variable) %>%
      mutate(satiation.level = round(satiation.level * degree.days / degree.days[region == gcam.DEU_REGION], digits = energy.DIGITS_CALOUTPUT)) %>%
      ungroup()

    # The service satiation in the final cal year can not be lower than the observed demand, so need to use pmax to set a floor on the quantity
    # First need to calculate the maximum quantities of demand over the historical time period, expressed per unit floorspace
    L244.tmp_pre <- L244.ThermalBaseService_EUR %>%
      left_join_error_no_match(L244.Floorspace_EUR %>%
                                 group_by(region, nodeInput,building.node.input,year) %>%
                                 summarise(base.building.size=sum(base.building.size)) %>%
                                 ungroup() %>%
                                 mutate(gcam.consumer= if_else(grepl("resid",nodeInput),"resid EUR","comm EUR"))
                               , by = c(LEVEL2_DATA_NAMES[["BldNodes"]], "year")) %>%
      mutate(service.per.flsp = base.service / base.building.size)

    # Adjustment for DEU: need to keep coal heating, which disappears from 1990.
    # Take the maximum service per flsp in DEU (1975)
    L244.tmp_pre_deu<-L244.tmp_pre %>% filter(region == gcam.DEU_REGION,thermal.building.service.input == "resid heating coal EUR")
    DEU.serv.perFlsp.coal<-max(L244.tmp_pre_deu$service.per.flsp)

    L244.tmp<-L244.tmp_pre %>%
      filter(year == MODEL_FINAL_BASE_YEAR) %>%
      select(-base.service, - base.building.size, -year) %>%
      mutate(service.per.flsp = if_else(region == gcam.DEU_REGION & thermal.building.service.input == "resid heating coal EUR",DEU.serv.perFlsp.coal,service.per.flsp))

    # Then, match in this quantity into the thermal service satiation and take the max
    L244.ThermalServiceSatiation_EUR <- L244.ThermalServiceSatiation_EUR %>%
      left_join(L244.tmp, by = c(LEVEL2_DATA_NAMES[["BldNodes"]], "thermal.building.service.input")) %>%
      mutate(satiation.level = round(pmax(satiation.level, service.per.flsp * 1.0001),
                                     digits = energy.DIGITS_CALOUTPUT)) %>%
      filter(grepl("modern",thermal.building.service.input) | grepl("comm",thermal.building.service.input)) %>%
      bind_rows(L244.ThermalServiceSatiation_EUR %>%
                  left_join(L244.tmp, by = c(LEVEL2_DATA_NAMES[["BldNodes"]], "thermal.building.service.input")) %>%
                  mutate(satiation.level = round(pmax(satiation.level, service.per.flsp * 1.0001),
                                                 digits = energy.DIGITS_CALOUTPUT)) %>%
                  filter(grepl("coal",thermal.building.service.input)) %>%
                  filter(service.per.flsp != 0)) %>%
      select(LEVEL2_DATA_NAMES[["ThermalServiceSatiation"]])

    #------------------------------------------------------
    # L244.ShellConductance_bld_EUR: Shell conductance (inverse of shell efficiency)
    L244.ShellConductance_bld_EUR <- L144.shell_eff_R_Y_EUR %>%
      rename(shell.conductance = value) %>%
      filter(year %in% MODEL_YEARS) %>%
      mutate(shell.conductance = round(shell.conductance, digits = energy.DIGITS_EFFICIENCY)) %>%
      left_join_error_no_match(GCAM_region_names, by = "GCAM_region_ID") %>%
      left_join_error_no_match(A44.gcam_consumer_EUR %>%
                                 select(-gcam.consumer) %>%
                                 #mutate(internal.gains.market.name=paste0(nodeInput,"-internal-gains-trial-market")) %>%
                                 distinct() %>%
                                 mutate(gcam.consumer= if_else(grepl("resid",nodeInput),"resid EUR","comm EUR"))
                               , by = c("supplysector" = "gcam.consumer")) %>%
      mutate(gcam.consumer = supplysector,
             shell.year = year,
             floor.to.surface.ratio = energy.FLOOR_TO_SURFACE_RATIO) %>%
      select(LEVEL2_DATA_NAMES[["ShellConductance"]])

    # L244.Supplysector_bld_EUR: Supplysector info for buildings
    L244.Supplysector_bld_EUR <- write_to_all_regions(A44.sector_EUR, c(LEVEL2_DATA_NAMES[["Supplysector"]], LOGIT_TYPE_COLNAME),
                                                      GCAM_region_names = GCAM_region_names)

    # L244.FinalEnergyKeyword_bld_EUR: Supply sector keywords for detailed building sector
    L244.FinalEnergyKeyword_bld_EUR <- write_to_all_regions(A44.sector_EUR, c(LEVEL2_DATA_NAMES[["FinalEnergyKeyword"]]),
                                                            GCAM_region_names = GCAM_region_names) %>%
      na.omit()

    # Subsector information
    ## Not all subsectors exist in all regions; heat is only modeled in selected regions
    ## The level1 end-use tech efficiency file has all of the combinations that exist
    L244.Tech_bld <- add.cg(L144.end_use_eff_EUR) %>%
      left_join_error_no_match(GCAM_region_names, by = "GCAM_region_ID") %>%
      # remove non matching region - tech pairs (e.g., Austria air-air pump north)
      mutate(service = sub("_d.*", "", supplysector)) %>%
      select(region, supplysector, subsector, technology) %>%
      distinct()


    # L244.SubsectorLogit_bld_EUR: Subsector logit exponents of building sector
    L244.SubsectorLogit_bld_EUR <- write_to_all_regions(A44.subsector_logit_EUR, c(LEVEL2_DATA_NAMES[["SubsectorLogit"]], LOGIT_TYPE_COLNAME),
                                                        GCAM_region_names = GCAM_region_names) %>%
      semi_join(L244.Tech_bld, by = c("region", "supplysector", "subsector"))


    # L244.SubsectorShrwt_bld_EUR and L244.SubsectorShrwtFllt_bld_EUR: Subsector shareweights of building sector
    if(any(!is.na(A44.subsector_shrwt_EUR$year))) {
      L244.SubsectorShrwt_bld_EUR <- A44.subsector_shrwt_EUR %>%
        filter(!is.na(year)) %>%
        write_to_all_regions(LEVEL2_DATA_NAMES[["SubsectorShrwt"]], GCAM_region_names = GCAM_region_names) %>%
        semi_join(L244.Tech_bld, by = c("region", "supplysector", "subsector"))
    }
    if(any(!is.na(A44.subsector_shrwt_EUR$year.fillout))) {
      L244.SubsectorShrwtFllt_bld_EUR <- A44.subsector_shrwt_EUR %>%
        filter(!is.na(year.fillout)) %>%
        write_to_all_regions(LEVEL2_DATA_NAMES[["SubsectorShrwtFllt"]], GCAM_region_names = GCAM_region_names) %>%
        semi_join(L244.Tech_bld, by = c("region", "supplysector", "subsector"))
    }

    # L244.SubsectorInterp_bld_EUR and L244.SubsectorInterpTo_bld_EUR: Subsector shareweight interpolation of building sector
    if(any(is.na(A44.subsector_interp_EUR$to.value))) {
      L244.SubsectorInterp_bld_EUR <- A44.subsector_interp_EUR %>%
        filter(is.na(to.value)) %>%
        write_to_all_regions(LEVEL2_DATA_NAMES[["SubsectorInterp"]], GCAM_region_names = GCAM_region_names) %>%
        semi_join(L244.Tech_bld, by = c("region", "supplysector", "subsector"))
    }
    if(any(!is.na(A44.subsector_interp_EUR$to.value))) {
      L244.SubsectorInterpTo_bld_EUR <- A44.subsector_interp_EUR %>%
        filter(!is.na(to.value)) %>%
        write_to_all_regions(LEVEL2_DATA_NAMES[["SubsectorInterpTo"]], GCAM_region_names = GCAM_region_names) %>%
        semi_join(L244.Tech_bld, by = c("region", "supplysector", "subsector"))
    }


    # L244.SubsectorInterp_bld_EUR and L244.SubsectorInterpTo_bld_EUR: Subsector shareweight interpolation of building sector
    L244.SubsectorInterpTo_bld_EUR <- A44.subsector_interp_EUR %>%
      write_to_all_regions(LEVEL2_DATA_NAMES[["SubsectorInterpTo"]], GCAM_region_names = GCAM_region_names) %>%
      semi_join(L244.Tech_bld, by = c("region", "supplysector", "subsector"))

    # Adjust shareweight interpolation for heatpumps in Europe by decile, based on the calibrated shareweights of a previous run
    L244.SubsectorInterpTo_bld_EUR <- L244.SubsectorInterpTo_bld_EUR %>%
      filter(subsector == unique(A44.subsector_interp_heatpump_EUR$subsector)) %>%
      select(-to.value) %>%
      mutate(from.year = as.character(from.year)) %>%
      left_join(A44.subsector_interp_heatpump_EUR, by = c("region", "supplysector", "subsector", "apply.to")) %>%
      mutate(from.year = MODEL_FINAL_BASE_YEAR,
             to.year = if_else(is.na(to.value) == T, as.integer(to.year.x), as.integer(to.year.y)),
             interpolation.function = if_else(is.na(to.value) == T, interpolation.function.x, interpolation.function.y)) %>%
      filter(complete.cases(to.value)) %>%
      select(LEVEL2_DATA_NAMES[["SubsectorInterpTo"]])

    L244.SubsectorInterp_bld_EUR <- anti_join(L244.SubsectorInterp_bld_EUR, L244.SubsectorInterpTo_bld_EUR, by = c("region", "supplysector", "subsector"))

    # The model applies an interpolation rule up to the period before to.year, so the final value is also written
    # as the shareweight of to.year. It is held constant afterwards.
    L244.SubsectorShrwt_bld_EUR <- L244.SubsectorInterpTo_bld_EUR %>%
      mutate(year = to.year, share.weight = to.value) %>%
      select(LEVEL2_DATA_NAMES[["SubsectorShrwt"]])


    # # Adjust interpolation rule to promote electricity penetration in developing economies
    # # There are some regions in which electric heating needs to be promoted due to very low values in base years:
    # elec_adj<-L144.base_service_EJ_serv_fuel_EUR %>%
    #   filter(year == 2015, fuel == "electricity", grepl("resid heating", service)) %>%
    #   group_by(GCAM_region_ID, sector, fuel, service, year) %>%
    #   summarise(value = sum(value)) %>%
    #   ungroup() %>%
    #   left_join_error_no_match(GCAM_region_names, by = "GCAM_region_ID") %>%
    #   left_join_error_no_match(L144.flsp_bm2_R_res_Yh_EUR %>% rename(flsp_bm2 = value),
    #                            by = c("GCAM_region_ID", "year", "region")) %>%
    #   mutate(value_gj_m2 = value / flsp_bm2) %>%
    #   arrange(value_gj_m2) %>%
    #   filter(value_gj_m2 <= 1e-03) %>%
    #   # take out Indonesia because it does not include heating demand
    #   filter(region != "Indonesia")
    #
    # elec_heat_regions<-unique(elec_adj$region)
    #
    # L244.SubsectorInterp_bld_EUR<-L244.SubsectorInterpTo_bld_EUR %>%
    #   mutate(interpolation.function = if_else(grepl("resid heating modern", supplysector) &
    #                                             region %in% elec_heat_regions &
    #                                             subsector %in% c("electricity"),
    #                                           "linear", interpolation.function),
    #          to.year = if_else(grepl("resid heating modern", supplysector) &
    #                              region %in% elec_heat_regions &
    #                              subsector %in% c("electricity"),
    #                            2050, to.year),
    #          to.value = if_else(grepl("resid heating modern", supplysector) &
    #                                             region %in% elec_heat_regions &
    #                                             subsector %in% c("electricity"),
    #                                           1, to.value)) %>%
    #   select(LEVEL2_DATA_NAMES[["SubsectorInterpTo"]])


    # L244.FuelPrefElast_bld_EUR: Fuel preference elasticities for buildings
    L244.FuelPrefElast_bld_EUR <- A44.fuelprefElasticity_EUR %>%
      mutate(year.fillout = min(MODEL_BASE_YEARS)) %>%
      write_to_all_regions(LEVEL2_DATA_NAMES[["FuelPrefElast"]], GCAM_region_names = GCAM_region_names) %>%
      semi_join(L244.Tech_bld, by = c("region", "supplysector", "subsector"))

    # L244.StubTech_bld_EUR: Identification of stub technologies for buildings
    L244.StubTech_bld_EUR <- L244.Tech_bld %>%
      rename(stub.technology = technology)

    # L244.PrimaryRenewKeyword_bld_EUR: Keywords of building renewable generation technologies
    A44.globaltech_keyword_EUR %>%
      repeat_add_columns(tibble(year = c(MODEL_BASE_YEARS, MODEL_FUTURE_YEARS))) %>%
      rename(sector.name = supplysector, subsector.name = subsector) ->
      L224.AllKeyword_h2

    L224.AllKeyword_h2 %>%
      filter(!is.na(primary.renewable)) %>%
      select(LEVEL2_DATA_NAMES[["GlobalTechYr"]], "primary.renewable") ->
      L244.PrimaryRenewKeyword_bld_EUR


    # L244.StubTechCalInput_bld_EUR: Calibrated energy consumption by buildings technologies
    L244.StubTechCalInput_bld_pre <- L144.in_EJ_R_bld_serv_tech_F_Yh_EUR %>%
      filter(year %in% MODEL_BASE_YEARS) %>%
      rename(calibrated.value = value) %>%
      mutate(calibrated.value = round(calibrated.value, energy.DIGITS_CALOUTPUT)) %>%
      left_join_error_no_match(GCAM_region_names, by = "GCAM_region_ID") %>%
      left_join_error_no_match(calibrated_techs_bld_det_EUR, by = c("sector", "service", "fuel", "subsector", "technology")) %>% # to have minicam.energy.input, gcam.consumer... and other columns
      mutate(share.weight.year = year,
             stub.technology = technology) %>%
      group_by(region, supplysector, subsector, year) %>%
      mutate(subs.share.weight = sum(calibrated.value)) %>%
      ungroup() %>%
      # If aggregated calibrated value > 0, set subsector shareweight to 1, else set to 0
      mutate(subs.share.weight = if_else(subs.share.weight > 0, 1, 0),
             # If calibrated value for specific technology > 0 , set tech shareweight to 1, else set to 0
             tech.share.weight = if_else(calibrated.value > 0, 1, 0)) %>%
      select(LEVEL2_DATA_NAMES[["StubTechCalInput"]])

    # L244.StubTechEff_bld_EUR: Assumed efficiencies (all years) of buildings technologies
    L244.StubTechEff_bld_pre <- L144.end_use_eff_EUR %>%
      filter(year %in% MODEL_YEARS) %>%
      mutate(value = round(value, energy.DIGITS_CALOUTPUT)) %>%
      rename(efficiency = value) %>%
      # Add region and input
      left_join_error_no_match(GCAM_region_names, by = "GCAM_region_ID") %>%
      left_join_error_no_match(calibrated_techs_bld_det_EUR, by = c("supplysector", "subsector", "technology")) %>%
      mutate(stub.technology = technology,
             market.name = region) %>%
      select(LEVEL2_DATA_NAMES[["StubTechEff"]])

    # L244.GlobalTechShrwt_bld_EUR: Default shareweights for global building technologies
    L244.GlobalTechShrwt_bld_EUR <- A44.globaltech_shrwt_EUR %>%
      # Repeat for all model years
      complete(nesting(supplysector, subsector, technology), year = c(year, MODEL_YEARS)) %>%
      # Interpolate
      group_by(supplysector, subsector, technology) %>%
      mutate(share.weight = approx_fun(year, value, rule = 2)) %>%
      ungroup() %>%
      filter(year %in% MODEL_YEARS) %>%
      rename(sector.name = supplysector,
             subsector.name = subsector) %>%
      select(LEVEL2_DATA_NAMES[["GlobalTechYr"]], share.weight)

    # L244.GlobalTechInterp_bld_EUR: Default shareweight interpolation for heatpump building technologies
    L244.GlobalTechInterp_bld_EUR <- A44.globaltech_interp_EUR %>%
      set_years() %>%
      rename(sector.name = supplysector, subsector.name = subsector) %>%
      # included to strip attributes from assumption file
      mutate(sector.name = sector.name)


    # L244.GlobalTechCost_bld_EUR: Non-fuel costs of global building technologies
    L244.GlobalTechCost_bld_EUR <- add.cg(L144.NEcost_75USDGJ_EUR) %>%
      mutate(input.cost = round(NEcostPerService, energy.DIGITS_COST)) %>%
      repeat_add_columns(tibble(year = MODEL_YEARS)) %>%
      rename(sector.name = supplysector,
             subsector.name = subsector) %>%
      mutate(minicam.non.energy.input = "non-energy") %>%
      select(LEVEL2_DATA_NAMES[["GlobalTechCost"]])

    FCR <- (socioeconomics.DEFAULT_INTEREST_RATE * (1+socioeconomics.DEFAULT_INTEREST_RATE)^socioeconomics.BUILDINGS_CAP_PAYMENTS) /
      ((1+socioeconomics.DEFAULT_INTEREST_RATE)^socioeconomics.BUILDINGS_CAP_PAYMENTS -1)
    L244.GlobalTechCost_bld_EUR %>%
      mutate(capital.coef = socioeconomics.BUILDINGS_CAPITAL_RATIO / FCR,
             # note consumer ACs, etc are technically not investment but rather "consumer durable"
             tracking.market = if_else(grepl('resid', sector.name),
                                       socioeconomics.EN_DURABLE_MARKET_NAME, socioeconomics.EN_CAPITAL_MARKET_NAME),
             depreciation.rate = socioeconomics.BUILDINGS_DEPRECIATION_RATE) %>%
      select(LEVEL2_DATA_NAMES[['GlobalTechTrackCapital']]) ->
      L244.GlobalTechTrackCapital_bld_EUR


    # Retirement for building technologies
    # L244.GlobalTechSCurve_bld_EUR: Retirement rates for building technologies
    L244.globaltech_retirement_EUR <- A44.globaltech_retirement_EUR %>%
      left_join(A44.cost_efficiency_EUR %>%
                  select(supplysector, subsector, technology, lifetime_ok = lifetime),
                by = c('supplysector', 'subsector', 'technology')) %>%  # Join on all relevant columns
      mutate(lifetime = lifetime_ok) %>%
      mutate(half.life = lifetime / 2) %>%
      tidyr::expand_grid(unique(L106.income_shares %>%
                                  select(gcam.consumer))) %>%
      mutate(supplysector = if_else(grepl('resid',supplysector),
                                    paste(supplysector, gcam.consumer, sep = '_'),
                                    supplysector))

    L244.GlobalTechSCurve_bld_EUR <- L244.GlobalTechCost_bld_EUR %>%
      filter(year %in% MODEL_FINAL_BASE_YEAR,
             sector.name %in% L244.globaltech_retirement_EUR$supplysector) %>%
      left_join(L244.globaltech_retirement_EUR,
                by = c("sector.name" = "supplysector",
                       "subsector.name" = "subsector",
                       "technology")) %>%
      filter(!is.na(lifetime)) %>%
      mutate(year = MODEL_FINAL_BASE_YEAR) %>%
      select(any_of(LEVEL2_DATA_NAMES[["GlobalTechSCurve"]])) %>%
      # commercial rows are repeated once per income group; keep one copy
      distinct()

    #===============================================================================
    # 2. GlobalTechProfitShutdown - Profit shutdown parameters for building technologies
    #    Applied to all model years (base and future)
    #===============================================================================

    # First, create a template with all technology-year combinations
    # Get all technologies from A44.cost_efficiency_EUR
    tech_base <- A44.cost_efficiency_EUR %>%
      select(supplysector, subsector, technology) %>%
      distinct()

    # Get all model years (base + future)
    all_years <- c(MODEL_FINAL_BASE_YEAR, MODEL_FUTURE_YEARS)

    # Create the profit shutdown table using the inputs from A44.cost_efficiency_EUR
    L244.GlobalTechProfitShutdown_bld_EUR <- A44.cost_efficiency_EUR %>%
      # Select relevant columns (now including the new profit shutdown parameters)
      select(supplysector, subsector, technology,
             median.shutdown.point, profit.shutdown.steepness) %>%
      # Expand to include all GCAM consumers (for residential technologies)
      tidyr::expand_grid(unique(L106.income_shares %>% select(gcam.consumer))) %>%
      # Modify supplysector for residential technologies (add consumer suffix)
      mutate(supplysector = if_else(grepl('resid', supplysector),
                                    paste(supplysector, gcam.consumer, sep = '_'),
                                    supplysector)) %>%
      # Expand to include all years
      tidyr::expand_grid(year = all_years) %>%
      # Rename columns to match what LEVEL2_DATA_NAMES[["GlobalTechProfitShutdown"]] expects
      rename(sector.name = supplysector,
             subsector.name = subsector) %>%
      # Select columns in the order expected by LEVEL2_DATA_NAMES
      select(LEVEL2_DATA_NAMES[["GlobalTechProfitShutdown"]]) %>%
      # commercial rows are repeated once per income group; keep one copy
      distinct()

    #===============================================================================
    # 3. GlobalTechLifetime - Lifetime values for building technologies
    #    Applied to all model years (base and future)
    #===============================================================================

    # Get all model years (base + future)
    all_years <- c(MODEL_FINAL_BASE_YEAR, MODEL_FUTURE_YEARS)

    # Create the lifetime table
    L244.GlobalTechLifetime_bld_EUR <- A44.cost_efficiency_EUR %>%
      # Select relevant columns including lifetime
      select(supplysector, subsector, technology, lifetime) %>%
      # Expand to include all GCAM consumers (for residential technologies)
      tidyr::expand_grid(unique(L106.income_shares %>% select(gcam.consumer))) %>%
      # Modify supplysector for residential technologies (add consumer suffix)
      mutate(supplysector = if_else(grepl('resid', supplysector),
                                    paste(supplysector, gcam.consumer, sep = '_'),
                                    supplysector)) %>%
      # Expand to include all years
      tidyr::expand_grid(year = all_years) %>%
      # Rename columns to match what LEVEL2_DATA_NAMES[["GlobalTechLifetime"]] expects
      rename(sector.name = supplysector,
             subsector.name = subsector) %>%
      # Select columns in the order expected by LEVEL2_DATA_NAMES
      select(LEVEL2_DATA_NAMES[["GlobalTechLifetime"]]) %>%
      # commercial rows are repeated once per income group; keep one copy
      distinct()

    # L244.StubTechIntGainOutputRatio_EUR: Output ratios of internal gain energy from non-thermal building services
    L244.StubTechIntGainOutputRatio_pre <- L144.internal_gains_EUR %>%
      filter(year %in% MODEL_YEARS) %>%
      # Round and rename value
      mutate(value = round(value, energy.DIGITS_EFFICIENCY)) %>%
      rename(internal.gains.output.ratio = value) %>%
      # Add region name
      left_join_error_no_match(GCAM_region_names, by = "GCAM_region_ID") %>%
      # Add building.node.input
      left_join_error_no_match(calibrated_techs_bld_det_EUR %>%
                                 select(supplysector, subsector, technology, building.node.input) %>%
                                 distinct(), by = c("supplysector", "subsector", "technology")) %>%
      # Add internal.gains.market.name
      left_join_error_no_match(A44.gcam_consumer_EUR %>%
                                 select(-gcam.consumer) %>%
                                 #mutate(internal.gains.market.name=paste0(nodeInput,"-internal-gains-trial-market")) %>%
                                 distinct() %>%
                                 mutate(gcam.consumer= if_else(grepl("resid",nodeInput),"resid EUR","comm EUR"))
                               , by = "building.node.input") %>%
      select(LEVEL2_DATA_NAMES[["TechYr"]], internal.gains.output.ratio, internal.gains.market.name)

    # L244.Intgains_scalar_EUR: Scalers relating internal gain energy to increased/reduced cooling/heating demands
    variable <- c("HDD", "CDD")
    InternalGainsScalar_DEU <- c(energy.INTERNAL_GAINS_SCALAR_DEU_H, energy.INTERNAL_GAINS_SCALAR_DEU_C)
    DEU.base.scalar <- tibble(variable, InternalGainsScalar_DEU)

    L244.Intgains_scalar_EUR <- L244.ThermalServiceSatiation_EUR %>%
      mutate(variable = if_else(thermal.building.service.input %in% heating_services, "HDD", "CDD")) %>%
      left_join_error_no_match(DEU.base.scalar, by = "variable") %>%
      left_join_error_no_match(L244.HDDCDD_normal_R_Y, by = c("region", "variable")) %>%
      mutate(agg.thermal.building.service.input = if_else(variable == "CDD","cooling","heating")) %>%
      left_join_error_no_match(L244.ThermalServiceSatiation_EUR %>%
                                 mutate(variable = if_else(thermal.building.service.input %in% heating_services, "HDD", "CDD")) %>%
                                 left_join_error_no_match(DEU.base.scalar, by = "variable") %>%
                                 left_join_error_no_match(L244.HDDCDD_normal_R_Y, by = c("region", "variable")) %>%
                                 mutate(agg.thermal.building.service.input = if_else(variable == "CDD","cooling","heating")) %>%
                                 filter(region == gcam.DEU_REGION) %>%
                                 rename(degree.days.deu = degree.days) %>%
                                 select(-region,-satiation.level,-thermal.building.service.input) %>%
                                 distinct()
                               , by = c("gcam.consumer", "nodeInput", "building.node.input", "variable",
                                        "InternalGainsScalar_DEU", "agg.thermal.building.service.input")) %>%
      select(-agg.thermal.building.service.input) %>%
      mutate(scalar_mult = degree.days / degree.days.deu) %>%
      mutate(internal.gains.scalar = round(InternalGainsScalar_DEU * scalar_mult, energy.DIGITS_HDDCDD)) %>%
      select(LEVEL2_DATA_NAMES[["Intgains_scalar"]])

    # Need to remove any services (supplysectors and building-service-inputs) and intgains trial markets for services that don't exist in any years
    # L244.DeleteThermalService_EUR and L244.DeleteGenericService_EUR: Removing non-existent services, likely related to 0 HDD or CDD

    L244.DeleteThermalService_pre <- L244.ThermalBaseService_EUR %>%
      group_by(region, gcam.consumer, nodeInput, building.node.input, thermal.building.service.input) %>%
      summarise(base.service = max(base.service)) %>%
      ungroup()

    L244.DeleteThermalService_EUR<-calibrated_techs_bld_det_EUR %>%
      select(service) %>%
      distinct() %>%
      filter(service %in% thermal_services) %>%
      repeat_add_columns(tibble(region = unique(GCAM_region_names$region))) %>%
      select(region,service) %>%
      left_join(L244.DeleteThermalService_pre %>% select(region,service=thermal.building.service.input,base.service), by = c("region", "service")) %>%
      #replace_na(list(base.service = 0)) %>%
      filter(complete.cases(.)) %>%
      filter(base.service == 0) %>%
      select(-base.service) %>%
      rename(supplysector = service) %>%
      repeat_add_columns(tibble(group=unique(L106.income_shares$gcam.consumer))) %>%
      mutate(gcam.consumer = if_else(grepl("resid",supplysector),"resid EUR","comm EUR"),
             nodeInput = gcam.consumer,
             building.node.input = if_else(grepl("resid",supplysector),"resid_building","comm_building")) %>%
      unite(gcam.consumer, c(gcam.consumer,group),sep="_") %>%
      separate(gcam.consumer, c("adj","group"),sep="_",remove = F) %>%
      # adjust commercial
      mutate(gcam.consumer = if_else(grepl("comm",gcam.consumer),"comm EUR",gcam.consumer)) %>%
      mutate(thermal.building.service.input = supplysector,
             supplysector =if_else(grepl("resid",gcam.consumer),paste0(supplysector,"_",group),supplysector),
             thermal.building.service.input = if_else(grepl("resid",gcam.consumer) ,paste0(thermal.building.service.input,"_",group),thermal.building.service.input)) %>%
      select(LEVEL2_DATA_NAMES[["DeleteThermalService"]]) %>%
      # commercial rows are repeated once per income group; keep one copy
      distinct()

    if (all(is.na(unique(L244.DeleteThermalService_EUR$region)))) {
      L244.DeleteThermalService_EUR <- L244.DeleteThermalService_EUR[0,]
    }

    # Generic services
    L244.DeleteGenericService_pre<-L244.GenericBaseService_EUR %>%
      group_by(region, gcam.consumer, nodeInput, building.node.input, building.service.input) %>%
      summarise(base.service = max(base.service)) %>%
      ungroup()

    L244.DeleteGenericService_EUR<-calibrated_techs_bld_det_EUR %>%
      select(service) %>%
      distinct() %>%
      filter(service %in% generic_services) %>%
      repeat_add_columns(tibble(region = unique(GCAM_region_names$region))) %>%
      select(region,service) %>%
      left_join(L244.DeleteGenericService_pre %>% select(region,service=building.service.input,base.service), by = c("region", "service")) %>%
      #replace_na(list(base.service = 0)) %>%
      filter(complete.cases(.)) %>%
      filter(base.service == 0) %>%
      select(-base.service) %>%
      rename(supplysector = service) %>%
      repeat_add_columns(tibble(group=unique(L106.income_shares$gcam.consumer))) %>%
      mutate(gcam.consumer = if_else(grepl("resid",supplysector),"resid EUR","comm EUR"),
             nodeInput = gcam.consumer,
             building.node.input = if_else(grepl("resid",supplysector),"resid_building","comm_building")) %>%
      unite(gcam.consumer, c(gcam.consumer,group),sep="_") %>%
      separate(gcam.consumer, c("adj","group"),sep="_",remove = F) %>%
      # adjust commercial
      mutate(gcam.consumer = if_else(grepl("comm",gcam.consumer),"comm EUR",gcam.consumer)) %>%
      mutate(building.service.input = supplysector,
             supplysector =if_else(grepl("resid",gcam.consumer),paste0(supplysector,"_",group),supplysector),
             building.service.input = if_else(grepl("resid",gcam.consumer) ,paste0(building.service.input,"_",group),building.service.input)) %>%
      select(LEVEL2_DATA_NAMES[["DeleteGenericService"]]) %>%
      # commercial rows are repeated once per income group; keep one copy
      distinct()

    if (all(is.na(unique(L244.DeleteGenericService_EUR$region)))) {
      L244.DeleteGenericService_EUR <- L244.DeleteGenericService_EUR[0,]
    }

    #------------------------------------------------------
    # The demand for traditional fuels (coal) decreases as income raises -> Need to use a different functional form
    # From historical data we fit a function that includes:
    # - Negative income effect
    # - For price, the data does not show a clear trend, so negative price elasticities are taken from literature (could be easily changed by the user):
    #  -0.5 for coal. Given the fitted logarithmic model, they can be directly set as elasticieties n the regression.

    prelast_coal <- -0.5

    # First, estimate the parameters for the function to estimate coal demand:
    serv_coal<-L144.base_service_EJ_serv_fuel_EUR %>%
      rename(en_EJ = value) %>%
      filter(grepl("resid",service),
             fuel == "coal") %>%
      group_by(GCAM_region_ID, sector, fuel, service, year) %>%
      summarise(en_EJ = sum(en_EJ)) %>%
      ungroup() %>%
      filter(en_EJ != 0) %>%
      gcamdata::left_join_error_no_match(L102.pcgdp_thous90USD_Scen_R_Y_EUR %>% filter(scenario == socioeconomics.BASE_GDP_SCENARIO)
                                         , by = c("GCAM_region_ID", "year")) %>%
      rename(pcgdp_thous = value) %>%
      select(GCAM_region_ID,fuel,service,year,pcgdp_thous,en_EJ) %>%
      arrange(en_EJ) %>%
      left_join(L144.prices_bld_EUR %>% rename(service = market) %>% select(-region) %>% filter(grepl("coal",service)), by = c("GCAM_region_ID", "year","service")) %>%
      filter(price != 0) %>%
      left_join_error_no_match(L144.flsp_bm2_R_res_Yh_EUR, by = c("GCAM_region_ID", "year")) %>%
      rename(flsp = value) %>%
      mutate(en_EJ_flsp = en_EJ / flsp) %>%
      mutate(log_en_EJ_flsp = log(en_EJ_flsp),
             log_pcgdp_thous = log(pcgdp_thous),
             log_price = log(price),
             log_sq_pcgdp_thous = log_pcgdp_thous^2,
             GCAM_region_ID = as.character(GCAM_region_ID))

    # Split by sector to get a better fit:
    serv_coal_heat <- serv_coal %>% filter(grepl("heating", service))
    serv_coal_cooking <- serv_coal %>% filter(grepl("cooking", service))
    serv_coal_hotwater <- serv_coal %>% filter(grepl("hot water", service))
    serv_coal_oth <- serv_coal %>% filter(grepl("other", service))

    # Heating:
    fit_coal_heat <- lm(log_en_EJ_flsp ~ log_pcgdp_thous  + GCAM_region_ID,
                        data = serv_coal_heat)

    b1_coal_heat <- as.numeric(fit_coal_heat$coefficients[1])
    b2_coal_heat <- as.numeric(fit_coal_heat$coefficients[2])

    # Non-thermal services (cooking)
    fit_coal_cooking <- lm(log_en_EJ_flsp ~ log_pcgdp_thous  + GCAM_region_ID,
                           data = serv_coal_cooking)

    b1_coal_cooking <- as.numeric(fit_coal_cooking$coefficients[1])
    b2_coal_cooking <- as.numeric(fit_coal_cooking$coefficients[2])

    # Non-thermal services (hot water)
    fit_coal_hotwater <- lm(log_en_EJ_flsp ~ log_pcgdp_thous  + GCAM_region_ID,
                            data = serv_coal_hotwater)

    b1_coal_hotwater <- as.numeric(fit_coal_hotwater$coefficients[1])
    b2_coal_hotwater <- as.numeric(fit_coal_hotwater$coefficients[2])

    # Non-thermal services (other)
    fit_coal_oth <- lm(log_en_EJ_flsp ~ log_pcgdp_thous  + GCAM_region_ID,
                       data = serv_coal_oth)

    b1_coal_oth <- as.numeric(fit_coal_oth$coefficients[1])
    b2_coal_oth <- as.numeric(fit_coal_oth$coefficients[2])

    # Check the coal regressions: intercept and income coefficient must exist and be finite;
    # traditional-fuel (coal) demand is expected to fall with income, so warn if the income coefficient is >= 0
    coal_fits <- list(heat = fit_coal_heat, cooking = fit_coal_cooking,
                      hotwater = fit_coal_hotwater, oth = fit_coal_oth)
    for (fit_name in names(coal_fits)) {
      coef <- coal_fits[[fit_name]]$coefficients
      stopifnot(length(coef) >= 2,
                names(coef)[2] == "log_pcgdp_thous",
                !anyNA(coef[1:2]))
      if (coef[2] >= 0) {
        warning("Coal regression (", fit_name, "): income coefficient is >= 0 (", round(coef[2], 4), ")")
      }
    }

    #------------------------------------------------------
    # In order to make the function flexible to the implementation of multiple consumers, the satiation impedance (mu) and the calibration coefficent (k)
    # are calibrated in the DS per region.
    # Here we create L244.ThermalServiceImpedance_EUR and L244.GenericServiceImpedance_EUR, L244.GenericServiceCoef_EUR, and L244.ThermalServiceCoef_EUR

    # 1-L244.GenericServiceImpedance_EUR
    L244.GenericServiceImpedance_allvars <- L244.GenericServiceSatiation_EUR %>%
      left_join_error_no_match(A_regions %>% select(region,GCAM_region_ID),by = "region") %>%
      # Only modern services use impedance
      # filter(!grepl("coal",building.service.input)) %>%
      left_join_error_no_match(L144.base_service_EJ_serv_EUR %>%  filter(year==MODEL_FINAL_BASE_YEAR, service %in% generic_services)
                               %>% rename(building.service.input = service),
                               by=c("GCAM_region_ID","building.service.input")) %>%
      rename(base_service_EJ = value) %>%
      left_join_error_no_match(L244.Floorspace_EUR %>%
                                 group_by(region, nodeInput,building.node.input,year) %>%
                                 summarise(base.building.size=sum(base.building.size)) %>%
                                 ungroup() %>%
                                 mutate(gcam.consumer = if_else(grepl("resid",nodeInput),"resid EUR","comm EUR"))
                               ,by=c("region","year","gcam.consumer","nodeInput","building.node.input")) %>%
      mutate(base_serv_flsp=base_service_EJ / base.building.size) %>%
      select(-base_service_EJ,-base.building.size) %>%
      # Add pcGDP
      left_join_error_no_match(L102.pcgdp_thous90USD_Scen_R_Y_EUR %>% filter(scenario==socioeconomics.BASE_GDP_SCENARIO),
                               by=c("year","GCAM_region_ID")) %>%
      rename(pcGDP_thous90USD = value) %>%
      # Add service prices: At this point, we read the calibrated prices from GCAM v5.4 (L144.prices_bld_EUR)
      filter(year==MODEL_FINAL_BASE_YEAR) %>%
      left_join_error_no_match(L144.prices_bld_EUR  %>%
                                 rename(building.service.input = market) %>%
                                 filter(building.service.input %in% generic_services, year == MODEL_FINAL_BASE_YEAR),
                               by=c("region","year","building.service.input","GCAM_region_ID")) %>%
      # Known issue: for Luxembourg and Iceland (resid others modern) the satiation level ends up below the base service per
      # unit of floorspace, so log() returns NaN; it is replaced by 0 below (see 'Remove NaN/Inf values'). The warning is
      # silenced on purpose; the effect is negligible (~1e-5 EJ) and the fix is left for 8.11.2 (see pendientes_revision_8p11p2)
      mutate(`satiation-impedance` = (log(2)*((pcGDP_thous90USD*1000/def9075)/price)) / suppressWarnings(log((satiation.level)/(satiation.level-base_serv_flsp)))) %>%
      # Check with an adder to be 0!!!!
      rename(observed_base_serv_perflsp = base_serv_flsp) %>%
      mutate(thermal_load = 1) %>%
      mutate(afford=(pcGDP_thous90USD*1000/def9075) / price) %>%
      mutate(serv_density=satiation.level * (1-exp((-log(2)/`satiation-impedance`) * afford))) %>%
      mutate(serv_density = if_else(grepl("coal",building.service.input),observed_base_serv_perflsp,serv_density)) %>%
      mutate(serv_density2 = serv_density) %>%
      mutate(coef = observed_base_serv_perflsp / serv_density*thermal_load) %>%
      mutate(est_base_serv_perflsp = coef * thermal_load * serv_density) %>%
      mutate(bias.adder = round(est_base_serv_perflsp-observed_base_serv_perflsp,energy.DIGITS_BIAS_ADDER)) %>%
      # Remove NaN/Inf values (Iceland/Turkey...)
      mutate(`satiation-impedance` = if_else(`satiation-impedance` %in% c(Inf, NaN), 0, `satiation-impedance`),
             est_base_serv_perflsp = if_else(est_base_serv_perflsp %in% c(Inf, NaN), 0, est_base_serv_perflsp),
             bias.adder = if_else(bias.adder %in% c(Inf, NaN), 0, bias.adder),
             coef = if_else(coef %in% c(Inf, NaN), 0, coef))



    L244.GenericServiceImpedance_EUR<-L244.GenericServiceImpedance_allvars %>%
      select(LEVEL2_DATA_NAMES[["GenericServiceImpedance"]]) %>%
      filter(grepl("resid",gcam.consumer),
             grepl("modern",building.service.input)) %>%
      repeat_add_columns(tibble(group=unique(L106.income_shares$gcam.consumer))) %>%
      unite(gcam.consumer,c("gcam.consumer","group"),sep = "_") %>%
      bind_rows(L244.GenericServiceImpedance_allvars %>%
                  select(LEVEL2_DATA_NAMES[["GenericServiceImpedance"]]) %>%
                  filter(grepl("comm",gcam.consumer))) %>%
      mutate(`satiation-impedance` = round(`satiation-impedance`,energy.DIGITS_SATIATION_IMPEDANCE))



    L244.GenericServiceCoef_EUR<-L244.GenericServiceImpedance_allvars %>%
      select(LEVEL2_DATA_NAMES[["GenericServiceCoef"]]) %>%
      filter(grepl("resid",gcam.consumer),
             grepl("modern",building.service.input)) %>%
      repeat_add_columns(tibble(group=unique(L106.income_shares$gcam.consumer))) %>%
      unite(gcam.consumer,c("gcam.consumer","group"),sep = "_") %>%
      bind_rows(L244.GenericServiceImpedance_allvars %>%
                  select(LEVEL2_DATA_NAMES[["GenericServiceCoef"]]) %>%
                  filter(grepl("comm",gcam.consumer))) %>%
      mutate(coef = round(coef,energy.DIGITS_COEFFICIENT))



    # 2-L244.ThermalServiceImpedance_EUR

    # First calculate internal gains
    L244.internal_gains<-L244.StubTechCalInput_bld_pre %>%
      # Add in efficiency by technology
      left_join_error_no_match(L244.StubTechEff_bld_pre,
                               by = c("region","supplysector", "subsector" ,
                                      "stub.technology", "year", "minicam.energy.input")) %>%
      # Calculate base.service = calibrated.value(energy) * efficiency
      mutate(base.service = round(calibrated.value * efficiency, energy.DIGITS_CALOUTPUT)) %>%
      # use left join because not all services produce internal gains
      left_join(L244.StubTechIntGainOutputRatio_pre,
                by = c("region","supplysector", "subsector" ,
                       "stub.technology"="technology", "year")) %>%
      filter(complete.cases(.)) %>%
      mutate(int_gains = base.service*internal.gains.output.ratio,
             gcam.consumer = if_else(grepl("comm",supplysector),"comm EUR","resid EUR")) %>%
      group_by(region,gcam.consumer,year) %>%
      summarise(int_gains = sum(int_gains)) %>%
      ungroup() %>%
      rename(intGains_EJ= int_gains)


    L244.ThermalServiceImpedance_allvars<-L244.ThermalServiceSatiation_EUR %>%
      left_join_error_no_match(A_regions %>% select(region,GCAM_region_ID),by="region") %>%
      left_join_error_no_match(L144.base_service_EJ_serv_EUR %>%  filter(year==MODEL_FINAL_BASE_YEAR, service %in% thermal_services)
                               %>% rename(thermal.building.service.input=service),
                               by=c("GCAM_region_ID","thermal.building.service.input")) %>%
      rename(base_service_EJ = value) %>%
      left_join_error_no_match(L244.Floorspace_EUR %>%
                                 group_by(region, nodeInput,building.node.input,year) %>%
                                 summarise(base.building.size=sum(base.building.size)) %>%
                                 ungroup() %>%
                                 mutate(gcam.consumer = if_else(grepl("resid",nodeInput),"resid EUR","comm EUR"))
                               ,by=c("region","year","gcam.consumer","nodeInput","building.node.input")) %>%
      mutate(base_serv_flsp = base_service_EJ / base.building.size) %>%
      # Bring the variables to calculate s0 (thermal load)
      mutate(dd=if_else(grepl("cooling",thermal.building.service.input),"CDD","HDD")) %>%
      left_join_error_no_match(L244.HDDCDD_scen_R_Y %>% filter(year == MODEL_FINAL_BASE_YEAR,
                                                               GCM == "no_GCM") %>%
                                 rename(dd = variable) %>%
                                 select(-GCM,-SRES),
                               by=c("GCAM_region_ID","region","year","dd")) %>%
      rename(degree.days = value) %>%
      left_join_error_no_match(L244.ShellConductance_bld_EUR %>% select(-shell.year) %>% filter(year == MODEL_FINAL_BASE_YEAR),
                               by=c("region","year","gcam.consumer","nodeInput","building.node.input")) %>%
      left_join_error_no_match(L244.internal_gains %>% filter(year == MODEL_FINAL_BASE_YEAR), by=c("region","year","gcam.consumer")) %>%
      left_join_error_no_match(L244.Intgains_scalar_EUR,by = c("region","gcam.consumer","nodeInput",
                                                               "building.node.input","thermal.building.service.input")) %>%
      mutate(intGains_EJ_serv = intGains_EJ / base.building.size) %>%
      mutate(thermal_load = degree.days * shell.conductance * floor.to.surface.ratio + internal.gains.scalar*intGains_EJ_serv) %>%
      select(-base.building.size) %>%
      left_join_error_no_match(L102.pcgdp_thous90USD_Scen_R_Y_EUR %>% filter(scenario == socioeconomics.BASE_GDP_SCENARIO),
                               by = c("year","GCAM_region_ID")) %>%
      rename(pcGDP_thous90USD = value) %>%
      # Add service prices: At this point, we read the calibrated prices from GCAM v5.4 ("L144.prices_bld_EUR")
      # Use left_join bc there is no heating in Indonesia
      left_join(L144.prices_bld_EUR  %>%
                  rename(thermal.building.service.input = market) %>%
                  filter(thermal.building.service.input %in% thermal_services, year == MODEL_FINAL_BASE_YEAR),
                by=c("region","year","thermal.building.service.input","GCAM_region_ID")) %>%
      filter(complete.cases(.)) %>%
      mutate(`satiation-impedance` = (log(2)*((pcGDP_thous90USD*1000/def9075)/price))/log((satiation.level)/(satiation.level-base_serv_flsp))) %>%
      # Check with an adder to be 0!!!!
      rename(observed_base_serv_perflsp = base_serv_flsp) %>%
      mutate(afford = (pcGDP_thous90USD*1000/def9075) / price) %>%
      mutate(serv_density=satiation.level * (1-exp((-log(2)/`satiation-impedance`)*afford))) %>%
      mutate(serv_density = if_else(grepl("coal",thermal.building.service.input),observed_base_serv_perflsp,serv_density)) %>%
      mutate(coef = observed_base_serv_perflsp / (serv_density*thermal_load)) %>%
      mutate(est_base_serv_perflsp = coef * thermal_load * serv_density) %>%
      mutate(bias.adder = round(est_base_serv_perflsp-observed_base_serv_perflsp,energy.DIGITS_BIAS_ADDER)) %>%
      # Remove NaN/Inf values (Iceland - cooling)
      mutate(`satiation-impedance` = if_else(`satiation-impedance` %in% c(Inf, NaN), 0, `satiation-impedance`),
             est_base_serv_perflsp = if_else(est_base_serv_perflsp %in% c(Inf, NaN), 0, est_base_serv_perflsp),
             bias.adder = if_else(bias.adder %in% c(Inf, NaN), 0, bias.adder),
             coef = if_else(coef %in% c(Inf, NaN), 0, coef))

    L244.ThermalServiceImpedance_EUR<-L244.ThermalServiceImpedance_allvars %>%
      select(LEVEL2_DATA_NAMES[["ThermalServiceImpedance"]]) %>%
      filter(grepl("resid",gcam.consumer),
             grepl("modern",thermal.building.service.input)) %>%
      repeat_add_columns(tibble(group=unique(L106.income_shares$gcam.consumer))) %>%
      unite(gcam.consumer,c("gcam.consumer","group"),sep = "_") %>%
      bind_rows(L244.ThermalServiceImpedance_allvars %>%
                  select(LEVEL2_DATA_NAMES[["ThermalServiceImpedance"]]) %>%
                  filter(grepl("comm",gcam.consumer))) %>%
      mutate(`satiation-impedance` = round(`satiation-impedance`,energy.DIGITS_SATIATION_IMPEDANCE))

    L244.ThermalServiceCoef_EUR<-L244.ThermalServiceImpedance_allvars %>%
      select(LEVEL2_DATA_NAMES[["ThermalServiceCoef"]]) %>%
      filter(grepl("resid",gcam.consumer),
             grepl("modern",thermal.building.service.input)) %>%
      repeat_add_columns(tibble(group=unique(L106.income_shares$gcam.consumer))) %>%
      unite(gcam.consumer,c("gcam.consumer","group"),sep = "_") %>%
      bind_rows(L244.ThermalServiceImpedance_allvars %>%
                  select(LEVEL2_DATA_NAMES[["ThermalServiceCoef"]]) %>%
                  filter(grepl("comm",gcam.consumer))) %>%
      # adjust coal
      mutate(coef = if_else(grepl("coal",thermal.building.service.input),1,coef)) %>%
      mutate(coef = round(coef,energy.DIGITS_COEFFICIENT))


    #------------------------------------------------------
    # The region-level service is allocated to different consumers using "shares"
    # Shares are used to allocate observed regional eergy/service data across subregional consumers
    # L244.GenericBaseService_EUR and L244.ThermalBaseService_EUR are adjusted to have service data at consumer level within each region
    # We still need to compute the L244.GenericShares_pre to estimate the adder

    # L244.GenericBaseService_EUR adjusted -- non EU12 & EU15 regions
    L244.GenericBaseService_pre<-L244.GenericBaseService_EUR %>%
      left_join_error_no_match(A_regions %>% select(region,GCAM_region_ID),by="region") %>%
      left_join_error_no_match(L102.pcgdp_thous90USD_Scen_R_Y_EUR %>% filter(scenario == socioeconomics.BASE_GDP_SCENARIO),
                               by = c("year","GCAM_region_ID")) %>%
      rename(pcGDP_thous90USD = value) %>%
      left_join(L144.prices_bld_EUR  %>%
                  rename(building.service.input=market)
                ,by = c("region","year","building.service.input","GCAM_region_ID")) %>%
      replace_na(list(price = 0)) %>%
      left_join(L244.GenericServiceImpedance_allvars %>%
                  select(region,gcam.consumer,nodeInput,building.service.input,satiation.level,`satiation-impedance`)
                ,by=c("region","gcam.consumer","nodeInput","building.service.input")) %>%
      select(LEVEL2_DATA_NAMES[["GenericBaseService"]],satiation.level,`satiation-impedance`,pcGDP_thous90USD,price)

    L244.GenericShares_pre<-L244.GenericBaseService_pre %>%
      filter(grepl("resid",gcam.consumer)) %>%
      repeat_add_columns(tibble(group=unique(L106.income_shares$gcam.consumer))) %>%
      unite(gcam.consumer,c("gcam.consumer","group"),sep = "_") %>%
      bind_rows(L244.GenericBaseService_pre %>%
                  filter(grepl("comm",gcam.consumer))) %>%
      left_join_error_no_match(L101.Pop_thous_R_Yh_gr, by=c("year","region","gcam.consumer")) %>%
      rename(pop_thous_gr = pop_thous) %>%
      left_join_error_no_match(L101.Pop_thous_R_Yh_EUR, by=c("year","GCAM_region_ID")) %>%
      rename(pop_thous = value) %>%
      left_join_error_no_match(L244.SubregionalShares_EUR %>%
                                 select(-inc.year.fillout) %>%
                                 rename(year = pop.year.fillout)
                               , by=c("region","gcam.consumer","year")) %>%
      mutate(pcGDP_thous90USD_gr = (pcGDP_thous90USD * 1E3 * pop_thous * 1E3 * subregional.income.share) / (pop_thous_gr * 1E3 * 1E3)) %>%
      mutate(afford = (pcGDP_thous90USD_gr*1000/def9075) / price) %>%
      mutate(afford = if_else(is.infinite(afford),0,afford)) %>%
      left_join_error_no_match(bind_rows(L244.Floorspace_resid,L244.Floorspace_comm),
                               by = c("region", "gcam.consumer", "nodeInput", "building.node.input", "year")) %>%
      mutate(serv=(satiation.level * (1-exp((-log(2)/`satiation-impedance`)*afford))) * base.building.size) %>%
      # Adjust coal
      mutate(serv = if_else(grepl("heating coal",building.service.input),
                            exp(b1_coal_heat + b2_coal_heat * log(pcGDP_thous90USD_gr)  + prelast_coal * log(price)) * base.building.size,
                            serv)) %>%
      mutate(serv = if_else(grepl("cooking coal",building.service.input),
                            exp(b1_coal_cooking + b2_coal_cooking * log(pcGDP_thous90USD_gr)  + prelast_coal * log(price)) * base.building.size,
                            serv)) %>%
      mutate(serv = if_else(grepl("hot water coal",building.service.input),
                            exp(b1_coal_hotwater + b2_coal_hotwater * log(pcGDP_thous90USD_gr)  + prelast_coal * log(price)) * base.building.size,
                            serv)) %>%
      mutate(serv = if_else(grepl("others coal",building.service.input),
                            exp(b1_coal_oth + b2_coal_oth * log(pcGDP_thous90USD_gr)  + prelast_coal * log(price)) * base.building.size,
                            serv)) %>%
      mutate(serv = if_else(afford == 0, 0, serv))



    # L244.ThermalBaseService_EUR adjusted -- non EU12 & EU15 regions
    L244.ThermalBaseService_pre<-L244.ThermalBaseService_EUR %>%
      left_join_error_no_match(A_regions %>% select(region,GCAM_region_ID),by="region") %>%
      left_join_error_no_match(L102.pcgdp_thous90USD_Scen_R_Y_EUR %>% filter(scenario==socioeconomics.BASE_GDP_SCENARIO),
                               by=c("year","GCAM_region_ID")) %>%
      rename(pcGDP_thous90USD=value) %>%
      # Add service prices: At this point, we read the calibrated prices from GCAM v5.4 ("L144.prices_bld_EUR")
      left_join(L144.prices_bld_EUR  %>%
                  rename(thermal.building.service.input = market) %>%
                  filter(thermal.building.service.input %in% thermal_services),
                by=c("region","year","thermal.building.service.input","GCAM_region_ID")) %>%
      left_join(L244.ThermalServiceImpedance_allvars %>%
                  select(region,gcam.consumer,nodeInput,thermal.building.service.input,thermal_load,satiation.level,`satiation-impedance`) %>%
                  repeat_add_columns(tibble(year=MODEL_BASE_YEARS))
                ,by=c("region","gcam.consumer","nodeInput","thermal.building.service.input","year")) %>%
      select(LEVEL2_DATA_NAMES[["ThermalBaseService"]],satiation.level,`satiation-impedance`,thermal_load,pcGDP_thous90USD,price)


    L244.ThermalShares_pre<-L244.ThermalBaseService_pre %>%
      select(region,gcam.consumer,nodeInput,building.node.input,thermal.building.service.input,year,base.service,satiation.level,thermal_load,pcGDP_thous90USD,price,`satiation-impedance`) %>%
      filter(grepl("resid",gcam.consumer)) %>%
      repeat_add_columns(tibble(group=unique(L106.income_shares$gcam.consumer))) %>%
      unite(gcam.consumer,c("gcam.consumer","group"),sep = "_") %>%
      bind_rows(L244.ThermalBaseService_pre %>%
                  select(region,gcam.consumer,nodeInput,building.node.input,thermal.building.service.input,year,satiation.level,thermal_load,pcGDP_thous90USD,price,`satiation-impedance`) %>%
                  filter(grepl("comm",gcam.consumer))) %>%
      left_join_error_no_match(L101.Pop_thous_R_Yh_gr, by=c("year","region","gcam.consumer")) %>%
      rename(pop_thous_gr = pop_thous) %>%
      left_join_error_no_match(L101.Pop_thous_R_Yh_EUR, by=c("year","GCAM_region_ID")) %>%
      rename(pop_thous = value) %>%
      left_join_error_no_match(L244.SubregionalShares_EUR %>%
                                 select(-inc.year.fillout) %>%
                                 rename(year = pop.year.fillout)
                               , by=c("region","gcam.consumer","year")) %>%
      mutate(pcGDP_thous90USD_gr=(pcGDP_thous90USD * 1E3 * pop_thous * 1E3 * subregional.income.share) / (pop_thous_gr * 1E3 * 1E3),
             afford = (pcGDP_thous90USD_gr * 1000/def9075) / price,
             afford = if_else(is.infinite(afford),0,afford)) %>%
      left_join_error_no_match(bind_rows(L244.Floorspace_resid,L244.Floorspace_comm),
                               by = c("region", "gcam.consumer", "nodeInput", "building.node.input", "year")) %>%
      mutate(serv=(satiation.level * (1-exp((-log(2)/`satiation-impedance`)*afford))) * base.building.size) %>%
      # Adjust coal
      mutate(serv = if_else(grepl("heating coal",thermal.building.service.input),
                            exp(b1_coal_heat + b2_coal_heat * log(pcGDP_thous90USD_gr) + prelast_coal * log(price)) * base.building.size,
                            serv)) %>%
      mutate(serv = if_else(grepl("cooking coal",thermal.building.service.input),
                            exp(b1_coal_cooking + b2_coal_cooking * log(pcGDP_thous90USD_gr)  + prelast_coal * log(price)) * base.building.size,
                            serv)) %>%
      mutate(serv = if_else(grepl("hot water coal",thermal.building.service.input),
                            exp(b1_coal_hotwater + b2_coal_hotwater * log(pcGDP_thous90USD_gr)  + prelast_coal * log(price)) * base.building.size,
                            serv)) %>%
      mutate(serv = if_else(grepl("others coal",thermal.building.service.input),
                            exp(b1_coal_oth + b2_coal_oth * log(pcGDP_thous90USD_gr) + prelast_coal * log(price)) * base.building.size,
                            serv)) %>%
      mutate(serv = if_else(afford == 0, 0, serv))


    # HERE WE CALCULATE THE THERMAL AND GEENERIC SERVICES BASED ON L144 INFO:

    L244.Service_EUR <- L144.base_service_EJ_serv_hh_EUR %>%
      left_join_error_no_match(GCAM_region_names, by = "GCAM_region_ID") %>%
      filter(year %in% MODEL_BASE_YEARS) %>%
      select(region, gcam.consumer, building.service.input = service, year, base.service = value) %>%
      mutate(nodeInput = str_extract(gcam.consumer, "^[^_]+"),
             building.node.input = if_else(grepl("resid", building.service.input), "resid_building", "comm_building")) %>%
      mutate(base.service = round(base.service, energy.DIGITS_SERVICE))


    L244.GenericBaseService_EUR <- L244.Service_EUR %>%
      filter(building.service.input %in% generic_services)

    L244.ThermalBaseService_EUR <- L244.Service_EUR %>%
      filter(building.service.input %in% thermal_services) %>%
      rename(thermal.building.service.input = building.service.input)



    #------------------------------------------------------
    # Write a dataframe with all parameters for traditional fuels:
    L244.GenericTradFuelParams_EUR<- L244.GenericBaseService_EUR %>%
      filter(grepl("resid", nodeInput),
             !grepl("modern", building.service.input)) %>%
      select(-base.service) %>%
      mutate(b1 = if_else(grepl("cooking", building.service.input), b1_coal_cooking, NA_real_),
             b1 = if_else(grepl("hot water", building.service.input), b1_coal_hotwater, b1),
             b1 = if_else(grepl("others", building.service.input), b1_coal_oth, b1),
             b2 = if_else(grepl("cooking", building.service.input), b2_coal_cooking, NA_real_),
             b2 = if_else(grepl("hot water", building.service.input), b2_coal_hotwater, b2),
             b2 = if_else(grepl("others", building.service.input), b2_coal_oth, b2)) %>%
      separate(gcam.consumer, c("gcam.consumer", "group"), sep = '_') %>%
      mutate(gcam.consumer = paste0(gcam.consumer, "_", group),
             building.service.input = paste0(building.service.input, "_", group)) %>%
      select(-group) %>%
      mutate(prelast = prelast_coal) %>%
      select(LEVEL2_DATA_NAMES[["GenericTradFuelParams"]])


    L244.ThermalTradFuelParams_EUR<- L244.ThermalBaseService_EUR %>%
      filter(grepl("resid", nodeInput),
             !grepl("modern", thermal.building.service.input)) %>%
      select(-base.service) %>%
      mutate(b1 = b1_coal_heat,
             b2 = b2_coal_heat) %>%
      separate(gcam.consumer, c("gcam.consumer", "group"), sep = '_') %>%
      mutate(gcam.consumer = paste0(gcam.consumer, "_", group),
             thermal.building.service.input = paste0(thermal.building.service.input, "_", group)) %>%
      select(-group) %>%
      mutate(prelast = prelast_coal) %>%
      select(LEVEL2_DATA_NAMES[["ThermalTradFuelParams"]])


    #------------------------------------------------------
    # Bias adder: The difference between the observed and estimated data in final calibration year to capture the "unobservable" effects not captured by the variables in the model equations
    # Calculated using the shares
    # First estimate consumer-specific bias adder for different consumers within each region
    # To ensure that all the consumers are in the same path, make those consumer-specific adders transition to a common adder in 2030
    # This adder is calculated using regional data, and equally spliting the regional adder across consumer-groups.
    # This transition in three periods avoids drastic jumps from final calibration year to first model period.

    # Region-level per-capita income projection, used below to decay the coal bias adder
    # toward zero with rising income after it converges to a single region-wide value
    # (Adder.Conv.Year). Region-level only (not by gcam.consumer/decile): future-year,
    # decile-level population is not available in this data system, and this also preserves the
    # "converge to one shared adder by Adder.Conv.Year" design intent, so deciles keep moving
    # together after convergence.
    L244.RegionIncomeProj_EUR <- L102.pcgdp_thous90USD_Scen_R_Y_EUR %>%
      filter(scenario == socioeconomics.BASE_GDP_SCENARIO) %>%
      left_join_error_no_match(GCAM_region_names, by = "GCAM_region_ID") %>%
      rename(pcGDP_thous90USD = value) %>%
      select(region, year, pcGDP_thous90USD)

    # 1- Generic services
    trad_fuels_oth<-c("resid cooking coal EUR", "resid hot water coal EUR", "resid others coal EUR")
    modern_fuels_oth<-c("resid cooking modern EUR", "resid hot water modern EUR", "resid other appliance modern EUR", "resid others modern EUR")
    Adder.Conv.Year<-2030
    ADJ_MODEL_YEARS<-c(MODEL_BASE_YEARS,MODEL_FUTURE_YEARS[MODEL_FUTURE_YEARS >= Adder.Conv.Year])

    L244.GenericServiceAdder_aggObs<-L144.base_service_EJ_serv_EUR %>%
      filter(service %in% generic_services) %>%
      left_join_error_no_match(GCAM_region_names, by = "GCAM_region_ID") %>%
      group_by(region,year,service) %>%
      summarise(value = sum(value)) %>%
      ungroup() %>%
      rename(building.service.input = service,
             obs = value) %>%
      filter(year == MODEL_FINAL_BASE_YEAR)

    L244.GenericServiceAdder_aggObs_gr<-L244.GenericBaseService_EUR %>%
      filter(year == MODEL_FINAL_BASE_YEAR)

    # Coal
    L244.GenericServiceAdder_trad_pre<-L244.GenericShares_pre %>%
      filter(building.service.input %in% trad_fuels_oth) %>%
      mutate(est = serv) %>%
      select(region,year,gcam.consumer,building.service.input,est)

    L244.GenericServiceAdder_trad_pre_agg<-L244.GenericServiceAdder_trad_pre %>%
      group_by(region,year,building.service.input) %>%
      mutate(est_agg = sum(est)) %>%
      ungroup() %>%
      filter(year== MODEL_FINAL_BASE_YEAR) %>%
      left_join(L244.GenericServiceAdder_aggObs, by = c("region", "year", "building.service.input")) %>%
      filter(complete.cases(.)) %>%
      mutate(adder_bm2 = obs - est_agg) %>%
      left_join_error_no_match(L144.flsp_bm2_R_res_Yh_EUR %>% select(-gcam.consumer), by = c("region", "year")) %>%
      mutate(bias.adder = adder_bm2/value,
             nodeInput = "resid EUR",
             building.node.input = "resid_building") %>%
      # adjust zero adder if observed is 0
      mutate(bias.adder = if_else(obs==0,0,bias.adder)) %>%
      select(region,gcam.consumer,nodeInput,building.node.input,building.service.input,bias.adder)

    L244.GenericServiceAdder_trad<-L244.GenericServiceAdder_trad_pre %>%
      filter(year == MODEL_FINAL_BASE_YEAR) %>%
      left_join_error_no_match(L244.GenericServiceAdder_aggObs_gr, by = c("region", "year", "gcam.consumer", "building.service.input")) %>%
      left_join_error_no_match(L244.Floorspace_EUR, by = c("region", "year", "gcam.consumer", "nodeInput", "building.node.input")) %>%
      mutate(bias.adder.share = (base.service - est)/base.building.size,
             bias.adder.share = if_else(base.service==0,0,bias.adder.share)) %>%
      left_join_error_no_match(L244.GenericServiceAdder_trad_pre_agg, by = c("region", "gcam.consumer", "building.service.input", "nodeInput", "building.node.input")) %>%
      mutate(bias.adder = if_else(base.service==0,0,bias.adder)) %>%
      select(region,gcam.consumer,nodeInput,building.node.input,building.service.input,bias.adder.share,bias.adder.eq=bias.adder) %>%
      repeat_add_columns(tibble(year=ADJ_MODEL_YEARS)) %>%
      mutate(bias.adder = if_else(year!= MODEL_FINAL_BASE_YEAR,bias.adder.eq,bias.adder.share)) %>%
      complete(nesting(region,gcam.consumer, nodeInput,building.node.input,building.service.input), year = c(year, MODEL_YEARS)) %>%
      group_by(region,gcam.consumer, nodeInput,building.node.input,building.service.input) %>%
      mutate(bias.adder = approx_fun(year, bias.adder, rule = 1)) %>%
      ungroup() %>%
      # Decay the (now-flat, region-common) bias adder toward zero as income rises past
      # Adder.Conv.Year, using the same income elasticity estimated for the coal demand
      # function above. Without this, the additive bias adder is held flat forever while
      # floorspace keeps growing, so it never vanishes and can even dominate demand growth.
      # decay_factor is capped at 1 so it can only shrink the adder, never amplify it.
      mutate(b2_decay = case_when(
        grepl("cooking", building.service.input) ~ b2_coal_cooking,
        grepl("hot water", building.service.input) ~ b2_coal_hotwater,
        TRUE ~ b2_coal_oth)) %>%
      left_join_error_no_match(L244.RegionIncomeProj_EUR, by = c("region", "year")) %>%
      left_join_error_no_match(L244.RegionIncomeProj_EUR %>%
                                 filter(year == Adder.Conv.Year) %>%
                                 select(region, pcGDP_conv = pcGDP_thous90USD),
                               by = "region") %>%
      mutate(decay_factor = if_else(year >= Adder.Conv.Year,
                                    exp(b2_decay * (log(pcGDP_thous90USD) - log(pcGDP_conv))),
                                    1),
             decay_factor = pmin(decay_factor, 1),
             bias.adder = bias.adder * decay_factor) %>%
      select(LEVEL2_DATA_NAMES[["GenericServiceAdder"]])

    # Modern
    L244.GenericServiceAdder_modern_pre<-L244.GenericShares_pre %>%
      filter(building.service.input %in% modern_fuels_oth) %>%
      mutate(est = serv) %>%
      select(region,year,gcam.consumer,building.service.input,est)

    L244.GenericServiceAdder_modern_pre_agg<-L244.GenericServiceAdder_modern_pre %>%
      group_by(region,year,building.service.input) %>%
      mutate(est_agg = sum(est)) %>%
      ungroup() %>%
      filter(year== MODEL_FINAL_BASE_YEAR) %>%
      left_join(L244.GenericServiceAdder_aggObs, by = c("region", "year", "building.service.input")) %>%
      filter(complete.cases(.)) %>%
      mutate(adder_bm2 = obs - est_agg) %>%
      left_join_error_no_match(L144.flsp_bm2_R_res_Yh_EUR %>% select(-gcam.consumer), by = c("region", "year")) %>%
      mutate(bias.adder = adder_bm2/value,
             nodeInput = "resid EUR",
             building.node.input = "resid_building") %>%
      # adjust zero adder if observed is 0
      mutate(bias.adder = if_else(obs==0,0,bias.adder)) %>%
      select(region,gcam.consumer,nodeInput,building.node.input,building.service.input,bias.adder)

    L244.GenericServiceAdder_modern<-L244.GenericServiceAdder_modern_pre %>%
      filter(year == MODEL_FINAL_BASE_YEAR) %>%
      left_join_error_no_match(L244.GenericServiceAdder_aggObs_gr, by = c("region", "year", "gcam.consumer", "building.service.input")) %>%
      left_join_error_no_match(L244.Floorspace_EUR, by = c("region", "year", "gcam.consumer", "nodeInput", "building.node.input")) %>%
      mutate(bias.adder.share = (base.service - est)/base.building.size,
             bias.adder.share = if_else(base.service==0,0,bias.adder.share)) %>%
      left_join_error_no_match(L244.GenericServiceAdder_modern_pre_agg, by = c("region", "gcam.consumer", "building.service.input", "nodeInput", "building.node.input")) %>%
      mutate(bias.adder = if_else(base.service==0,0,bias.adder)) %>%
      select(region,gcam.consumer,nodeInput,building.node.input,building.service.input,bias.adder.share,bias.adder.eq=bias.adder) %>%
      repeat_add_columns(tibble(year=ADJ_MODEL_YEARS)) %>%
      mutate(bias.adder = if_else(year!= MODEL_FINAL_BASE_YEAR,bias.adder.eq,bias.adder.share)) %>%
      complete(nesting(region,gcam.consumer, nodeInput,building.node.input,building.service.input), year = c(year, MODEL_YEARS)) %>%
      group_by(region,gcam.consumer, nodeInput,building.node.input,building.service.input) %>%
      mutate(bias.adder = approx_fun(year, bias.adder, rule = 1)) %>%
      ungroup() %>%
      select(LEVEL2_DATA_NAMES[["GenericServiceAdder"]])


    L244.GenericServiceAdder_EUR<-bind_rows(L244.GenericServiceAdder_trad,L244.GenericServiceAdder_modern) %>%
      # add commercial
      bind_rows(L244.GenericShares_pre %>%
                  filter(year== MODEL_FINAL_BASE_YEAR) %>%
                  filter(grepl("comm",gcam.consumer)) %>%
                  mutate(bias.adder = 0) %>%
                  select(LEVEL2_DATA_NAMES[["GenericServiceAdder"]])) %>%
      mutate(bias.adder = round(bias.adder,energy.DIGITS_BIAS_ADDER))


    # 2- Thermal services

    trad_fuels_thermal<-c("resid cooling coal EUR","resid heating coal EUR")
    modern_fuels_thermal<-c("resid cooling modern EUR","resid heating modern EUR")

    L244.ThermalServiceAdder_aggObs<-L144.base_service_EJ_serv_EUR %>%
      filter(service %in% thermal_services) %>%
      left_join_error_no_match(GCAM_region_names, by = "GCAM_region_ID") %>%
      group_by(region,year,service) %>%
      summarise(value = sum(value)) %>%
      ungroup() %>%
      rename(thermal.building.service.input = service,
             obs = value) %>%
      filter(year== MODEL_FINAL_BASE_YEAR)

    L244.ThermalServiceAdder_aggObs_gr<-L244.ThermalBaseService_EUR %>%
      filter(year== MODEL_FINAL_BASE_YEAR)

    # Coal
    L244.ThermalServiceAdder_trad_pre<-L244.ThermalShares_pre %>%
      filter(thermal.building.service.input %in% trad_fuels_thermal) %>%
      mutate(est = serv) %>%
      select(region,year,gcam.consumer,thermal.building.service.input,est)

    L244.ThermalServiceAdder_trad_pre_agg<-L244.ThermalServiceAdder_trad_pre %>%
      group_by(region,year,thermal.building.service.input) %>%
      mutate(est_agg = sum(est)) %>%
      ungroup() %>%
      filter(year == MODEL_FINAL_BASE_YEAR) %>%
      left_join(L244.ThermalServiceAdder_aggObs, by = c("region", "year", "thermal.building.service.input")) %>%
      filter(complete.cases(.)) %>%
      mutate(adder_bm2 = obs - est_agg) %>%
      left_join_error_no_match(L144.flsp_bm2_R_res_Yh_EUR %>% select(-gcam.consumer), by = c("region", "year")) %>%
      mutate(bias.adder = adder_bm2/value,
             nodeInput = "resid EUR",
             building.node.input = "resid_building") %>%
      # adjust zero adder if observed is 0
      mutate(bias.adder = if_else(obs==0,0,bias.adder)) %>%
      select(region,gcam.consumer,nodeInput,building.node.input,thermal.building.service.input,bias.adder)

    L244.ThermalServiceAdder_trad<-L244.ThermalServiceAdder_trad_pre %>%
      filter(year== MODEL_FINAL_BASE_YEAR) %>%
      left_join_error_no_match(L244.ThermalServiceAdder_aggObs_gr, by = c("region", "year", "gcam.consumer", "thermal.building.service.input")) %>%
      left_join_error_no_match(L244.Floorspace_EUR, by = c("region", "year", "gcam.consumer", "nodeInput", "building.node.input")) %>%
      mutate(bias.adder.share = (base.service - est)/base.building.size,
             bias.adder.share = if_else(base.service==0,0,bias.adder.share)) %>%
      filter(complete.cases(.)) %>%
      left_join_error_no_match(L244.ThermalServiceAdder_trad_pre_agg, by = c("region", "gcam.consumer", "thermal.building.service.input", "nodeInput", "building.node.input")) %>%
      mutate(bias.adder = if_else(base.service==0,0,bias.adder)) %>%
      select(region,gcam.consumer,nodeInput,building.node.input,thermal.building.service.input,bias.adder.share,bias.adder.eq=bias.adder) %>%
      repeat_add_columns(tibble(year=ADJ_MODEL_YEARS)) %>%
      mutate(bias.adder = if_else(year!= MODEL_FINAL_BASE_YEAR,bias.adder.eq,bias.adder.share)) %>%
      complete(nesting(region,gcam.consumer, nodeInput,building.node.input,thermal.building.service.input), year = c(year, MODEL_YEARS)) %>%
      group_by(region,gcam.consumer, nodeInput,building.node.input,thermal.building.service.input) %>%
      mutate(bias.adder = approx_fun(year, bias.adder, rule = 1)) %>%
      ungroup() %>%
      # Same bias-adder income decay as for generic services above, applied to the thermal
      # (heating/cooling) coal services. Cooling gets b2_decay = 0 (unchanged/flat) since
      # there is no dedicated coal regression for cooling.
      mutate(b2_decay = if_else(grepl("heating", thermal.building.service.input), b2_coal_heat, 0)) %>%
      left_join_error_no_match(L244.RegionIncomeProj_EUR, by = c("region", "year")) %>%
      left_join_error_no_match(L244.RegionIncomeProj_EUR %>%
                                 filter(year == Adder.Conv.Year) %>%
                                 select(region, pcGDP_conv = pcGDP_thous90USD),
                               by = "region") %>%
      mutate(decay_factor = if_else(year >= Adder.Conv.Year,
                                    exp(b2_decay * (log(pcGDP_thous90USD) - log(pcGDP_conv))),
                                    1),
             decay_factor = pmin(decay_factor, 1),
             bias.adder = bias.adder * decay_factor) %>%
      select(LEVEL2_DATA_NAMES[["ThermalServiceAdder"]])

    # Modern
    L244.ThermalServiceAdder_modern_pre<-L244.ThermalShares_pre %>%
      filter(thermal.building.service.input %in% modern_fuels_thermal) %>%
      mutate(est = serv) %>%
      select(region,year,gcam.consumer,thermal.building.service.input,est)

    L244.ThermalServiceAdder_modern_pre_agg<-L244.ThermalServiceAdder_modern_pre %>%
      group_by(region,year,thermal.building.service.input) %>%
      mutate(est_agg = sum(est)) %>%
      ungroup() %>%
      filter(year == MODEL_FINAL_BASE_YEAR) %>%
      left_join(L244.ThermalServiceAdder_aggObs, by = c("region", "year", "thermal.building.service.input")) %>%
      filter(complete.cases(.)) %>%
      mutate(adder_bm2 = obs - est_agg) %>%
      left_join_error_no_match(L144.flsp_bm2_R_res_Yh_EUR %>% select(-gcam.consumer), by = c("region", "year")) %>%
      mutate(bias.adder = adder_bm2/value,
             nodeInput = "resid EUR",
             building.node.input = "resid_building") %>%
      # adjust zero adder if observed is 0
      mutate(bias.adder = if_else(obs==0,0,bias.adder)) %>%
      select(region,gcam.consumer,nodeInput,building.node.input,thermal.building.service.input,bias.adder)

    L244.ThermalServiceAdder_modern<-L244.ThermalServiceAdder_modern_pre %>%
      filter(year== MODEL_FINAL_BASE_YEAR) %>%
      left_join_error_no_match(L244.ThermalServiceAdder_aggObs_gr, by = c("region", "year", "gcam.consumer", "thermal.building.service.input")) %>%
      left_join_error_no_match(L244.Floorspace_EUR, by = c("region", "year", "gcam.consumer", "nodeInput", "building.node.input")) %>%
      mutate(bias.adder.share = (base.service - est)/base.building.size,
             bias.adder.share = if_else(base.service==0,0,bias.adder.share)) %>%
      filter(complete.cases(.)) %>%
      left_join_error_no_match(L244.ThermalServiceAdder_modern_pre_agg, by = c("region", "gcam.consumer", "thermal.building.service.input", "nodeInput", "building.node.input")) %>%
      mutate(bias.adder = if_else(base.service==0,0,bias.adder)) %>%
      select(region,gcam.consumer,nodeInput,building.node.input,thermal.building.service.input,bias.adder.share,bias.adder.eq=bias.adder) %>%
      repeat_add_columns(tibble(year=ADJ_MODEL_YEARS)) %>%
      mutate(bias.adder = if_else(year!= MODEL_FINAL_BASE_YEAR,bias.adder.eq,bias.adder.share)) %>%
      complete(nesting(region,gcam.consumer, nodeInput,building.node.input,thermal.building.service.input), year = c(year, MODEL_YEARS)) %>%
      group_by(region,gcam.consumer, nodeInput,building.node.input,thermal.building.service.input) %>%
      mutate(bias.adder = approx_fun(year, bias.adder, rule = 1)) %>%
      ungroup() %>%
      select(LEVEL2_DATA_NAMES[["ThermalServiceAdder"]])


    L244.ThermalServiceAdder_EUR<-bind_rows(L244.ThermalServiceAdder_trad,L244.ThermalServiceAdder_modern) %>%
      # add commercial
      bind_rows(L244.ThermalShares_pre %>%
                  filter(year== MODEL_FINAL_BASE_YEAR) %>%
                  filter(grepl("comm",gcam.consumer)) %>%
                  mutate(bias.adder = 0) %>%
                  select(LEVEL2_DATA_NAMES[["ThermalServiceAdder"]])) %>%
      mutate(bias.adder = round(bias.adder,energy.DIGITS_BIAS_ADDER))

    #------------------------------------------------------
    # Once the calibration process is finished at region level, several files need to be adjusted to multiple consumer groups:

    # Satiation level
    L244.GenericServiceSatiation_EUR<-L244.GenericServiceSatiation_EUR %>%
      filter(grepl("resid",gcam.consumer)) %>%
      repeat_add_columns(tibble(group=unique(L106.income_shares$gcam.consumer))) %>%
      unite(gcam.consumer,c("gcam.consumer","group"),sep = "_") %>%
      bind_rows(L244.GenericServiceSatiation_EUR %>%
                  filter(grepl("comm",gcam.consumer))) %>%
      select(LEVEL2_DATA_NAMES[["GenericServiceSatiation"]])


    L244.ThermalServiceSatiation_EUR<-L244.ThermalServiceSatiation_EUR %>%
      filter(grepl("resid",gcam.consumer)) %>%
      repeat_add_columns(tibble(group=unique(L106.income_shares$gcam.consumer))) %>%
      unite(gcam.consumer,c("gcam.consumer","group"),sep = "_") %>%
      bind_rows(L244.ThermalServiceSatiation_EUR %>%
                  filter(grepl("comm",gcam.consumer))) %>%
      select(LEVEL2_DATA_NAMES[["ThermalServiceSatiation"]])


    # Internal gains scalar
    L244.Intgains_scalar_EUR<-L244.Intgains_scalar_EUR %>%
      filter(grepl("resid",gcam.consumer)) %>%
      repeat_add_columns(tibble::tibble(cons.groups)) %>%
      separate(cons.groups,c("sector","cons.groups"),sep="_",remove = F) %>%
      select(-sector) %>%
      mutate(gcam.consumer = paste0(gcam.consumer,"_",cons.groups),
             thermal.building.service.input = paste0(thermal.building.service.input,"_",cons.groups)) %>%
      select(LEVEL2_DATA_NAMES[["Intgains_scalar"]]) %>%
      bind_rows(L244.Intgains_scalar_EUR %>%
                  filter(grepl("comm",gcam.consumer)))


    # Shell Efficiency
    # Adjust future years based on the rule used for expanding DEU-based efficiency to the RoW
    # Efficiency in region r = Efficiency in DEU * (HDD in region r / HDD in DEU)^(-0.05)*(GDP per capita in region r / GDP per capita in DEU)^elasticity
    # elasticity is assumed to linearly increase from -0.1 to -0.07 over the century
    # Given that DD are similar across consumer groups within each region, the rule is adapted to be exclusively GDP-driven:
    # Efficiency for consumer i = Regional average efficiency  * (GDP per capita for consumer i / Avergae regional GDP per capita)^elasticity

    # First, create the tibble with price elasticities
    L244.PrElast.shell<-tibble(shell.year=c(min(MODEL_FUTURE_YEARS),max(MODEL_FUTURE_YEARS)),prelast=c(-0.07,-0.1)) %>%
      complete(nesting(shell.year=MODEL_FUTURE_YEARS)) %>%
      mutate(prelast = if_else(is.na(prelast), approx_fun(shell.year, prelast, rule = 1), prelast)) %>%
      repeat_add_columns(tibble(region=unique(GCAM_region_names$region)))


    L244.ShellConductance_bld_noadj<-L244.ShellConductance_bld_EUR %>%
      filter(grepl("resid",gcam.consumer)) %>%
      repeat_add_columns(tibble(group=unique(L106.income_shares$gcam.consumer))) %>%
      unite(gcam.consumer,c("gcam.consumer","group"),sep = "_") %>%
      bind_rows(L244.ShellConductance_bld_EUR %>%
                  filter(grepl("comm",gcam.consumer))) %>%
      filter(gcam.consumer == "comm EUR") %>%
      bind_rows(L244.ShellConductance_bld_EUR %>%
                  filter(grepl("resid",gcam.consumer)) %>%
                  repeat_add_columns(tibble(group=unique(L106.income_shares$gcam.consumer))) %>%
                  unite(gcam.consumer,c("gcam.consumer","group"),sep = "_") %>%
                  bind_rows(L244.ShellConductance_bld_EUR %>%
                              filter(grepl("comm",gcam.consumer))) %>%
                  filter(grepl("resid",gcam.consumer) & year %in% MODEL_BASE_YEARS))

    L244.ShellConductance_bld_EUR<-L244.ShellConductance_bld_EUR %>%
      filter(grepl("resid",gcam.consumer)) %>%
      repeat_add_columns(tibble(group=unique(L106.income_shares$gcam.consumer))) %>%
      unite(gcam.consumer,c("gcam.consumer","group"),sep = "_") %>%
      bind_rows(L244.ShellConductance_bld_EUR %>%
                  filter(grepl("comm",gcam.consumer))) %>%
      anti_join(L244.ShellConductance_bld_noadj, by = c("region", "gcam.consumer", "nodeInput", "building.node.input", "year", "shell.conductance", "shell.year", "floor.to.surface.ratio")) %>%
      left_join_error_no_match(A_regions %>% select(region,GCAM_region_ID),by="region") %>%
      left_join_error_no_match(L102.pcgdp_thous90USD_Scen_R_Y_EUR %>% filter(scenario == socioeconomics.BASE_GDP_SCENARIO)
                               , by = c("GCAM_region_ID","year")) %>%
      rename(pcGDP_thous90USD = value) %>%
      left_join_error_no_match(L244.SubregionalShares_EUR %>%
                                 select(-inc.year.fillout) %>%
                                 rename(year = pop.year.fillout)
                               , by = c("region", "gcam.consumer","year")) %>%
      # we use population in 2015 as we don't have projections
      left_join_error_no_match(L101.Pop_thous_R_Yh_EUR %>% filter(year==MODEL_FINAL_BASE_YEAR), by = c("GCAM_region_ID")) %>%
      rename(pop_thous=value) %>%
      mutate(gdp=pcGDP_thous90USD*1E3*pop_thous*1E3) %>%
      mutate(pcGDP_thous90USD_gr=(gdp*subregional.income.share)/(pop_thous*1E3*subregional.population.share*1E3)) %>%
      select(region,gcam.consumer,nodeInput,building.node.input,shell.conductance,shell.year,
             floor.to.surface.ratio,pcGDP_thous90USD,pcGDP_thous90USD_gr) %>%
      left_join_error_no_match(L244.PrElast.shell,by=c("region","shell.year")) %>%
      mutate(adj_shell=(pcGDP_thous90USD_gr/pcGDP_thous90USD)^prelast,
             shell.conductance=shell.conductance*adj_shell,
             year=shell.year) %>%
      select(LEVEL2_DATA_NAMES[["ShellConductance"]]) %>%
      bind_rows(L244.ShellConductance_bld_noadj) %>%
      arrange(region,year,gcam.consumer) %>%
      # To avoid big jumps, we linearly interpolate the shell efficiency from final base year to 2100
      filter(year %in% c(MODEL_BASE_YEARS,2100)) %>%
      complete(nesting(region,gcam.consumer, nodeInput,building.node.input), year = c(year, MODEL_YEARS)) %>%
      mutate(shell.year = year) %>%
      group_by(region,gcam.consumer, nodeInput,building.node.input) %>%
      mutate(shell.conductance = approx_fun(year, shell.conductance, rule = 1),
             floor.to.surface.ratio = approx_fun(year, floor.to.surface.ratio, rule = 2)) %>%
      ungroup() %>%
      mutate(shell.conductance = round(shell.conductance,energy.DIGITS_SHELL))

    # Supplysectors are also disaggregated at consumer levels (to allow consumer-specific fuel-technology mixes)
    # First, adjust efficiencies and InterganGain I/O ratios
    L244.StubTechEff_bld_EUR<-add.cg(L244.StubTechEff_bld_pre)
    L244.StubTechIntGainOutputRatio_EUR<-add.cg(L244.StubTechIntGainOutputRatio_pre)

    # Finally need to calibrate the different technologies at consumer-group level
    L244.StubTechCalInput_bld_pre_hh <- L144.in_EJ_R_bld_serv_tech_F_Yh_hh_EUR %>%
      filter(year %in% MODEL_BASE_YEARS) %>%
      rename(calibrated.value = value) %>%
      mutate(calibrated.value = round(calibrated.value, energy.DIGITS_CALOUTPUT)) %>%
      left_join_error_no_match(GCAM_region_names, by = "GCAM_region_ID") %>%
      left_join_error_no_match(calibrated_techs_bld_det_EUR %>%
                                 select(-gcam.consumer),
                               by = c("sector", "service", "fuel", "subsector", "technology")) %>% # to have minicam.energy.input, gcam.consumer... and other columns
      mutate(share.weight.year = year,
             stub.technology = technology) %>%
      group_by(region, supplysector, subsector, year) %>%
      mutate(subs.share.weight = sum(calibrated.value)) %>%
      ungroup() %>%
      # If aggregated calibrated value > 0, set subsector shareweight to 1, else set to 0
      mutate(subs.share.weight = if_else(subs.share.weight > 0, 1, 0),
             # If calibrated value for specific technology > 0 , set tech shareweight to 1, else set to 0
             tech.share.weight = if_else(calibrated.value > 0, 1, 0)) %>%
      select(LEVEL2_DATA_NAMES[["StubTechCalInput"]], 'gcam.consumer')


    L244.StubTechCalInput_bld_comm<- L244.StubTechCalInput_bld_pre_hh %>%
      filter(grepl("comm",supplysector))

    L244.StubTechCalInput_bld_resid2<-L244.StubTechCalInput_bld_pre_hh %>%
      filter(grepl("resid",supplysector)) %>%
      mutate(supplysector = paste0(supplysector, str_extract(gcam.consumer, "(?<=EUR).*"))) %>%
      mutate(has_decile = str_detect(supplysector, "_d([1-9]|10)$")) %>%
      # split the data into two regions with gcam deciles and regions without.
      # repeat the rows for each decile in the second group
      dplyr::group_split(has_decile) %>%
      purrr::map_df(~ {
        if (unique(.x$has_decile) == FALSE) {
          .x %>%
            add.cg()
        } else {
          .x
        }
      }) %>%
      # clean up the helper column
      select(-has_decile)

    # complete with 0s the missing StubTechs using L244.StubTechEff_bld_EUR
    L244.StubTechCalInput_bld_resid <- L244.StubTechEff_bld_EUR %>%
      filter(year %in% MODEL_BASE_YEARS,
             grepl('resid', supplysector)) %>%
      left_join(L244.StubTechCalInput_bld_resid2, by = c('region','supplysector','subsector','stub.technology','year','minicam.energy.input')) %>%
      mutate(calibrated.value = if_else(is.na(calibrated.value), 0, calibrated.value)) %>%
      mutate(share.weight.year = if_else(is.na(share.weight.year), year, share.weight.year)) %>%
      mutate(tech.share.weight = if_else(is.na(tech.share.weight), 0, tech.share.weight)) %>%
      mutate(gcam.consumer = paste0('resid EUR', str_extract(supplysector, "(?<=EUR).*"))) %>%
      group_by(region, year, supplysector, subsector) %>%
      mutate(subs.share.weight = if_else(sum(calibrated.value, na.rm = T) > 0, 1, 0)) %>%
      ungroup()


    L244.StubTechCalInput_bld_EUR<-bind_rows(L244.StubTechCalInput_bld_resid,L244.StubTechCalInput_bld_comm)

    # Add consumer group to building.service.input and to thermal.building.service.input
    L244.ThermalBaseService_EUR<-L244.ThermalBaseService_EUR %>%
      filter(grepl("resid",gcam.consumer)) %>%
      separate(gcam.consumer,c("adj","group"), sep = "_",remove = F) %>%
      mutate(thermal.building.service.input = paste0(thermal.building.service.input,"_",group)) %>%
      select(LEVEL2_DATA_NAMES[["ThermalBaseService"]]) %>%
      bind_rows(L244.ThermalBaseService_EUR %>%
                  filter(grepl("comm",gcam.consumer)))

    L244.ThermalServiceCoef_EUR<-L244.ThermalServiceCoef_EUR %>%
      filter(grepl("resid",gcam.consumer)) %>%
      separate(gcam.consumer,c("adj","group"), sep = "_",remove = F) %>%
      mutate(thermal.building.service.input = paste0(thermal.building.service.input,"_",group)) %>%
      select(LEVEL2_DATA_NAMES[["ThermalServiceCoef"]]) %>%
      bind_rows(L244.ThermalServiceCoef_EUR %>%
                  filter(grepl("comm",gcam.consumer)))

    L244.ThermalServiceSatiation_EUR<-L244.ThermalServiceSatiation_EUR %>%
      filter(grepl("resid",gcam.consumer)) %>%
      separate(gcam.consumer,c("adj","group"), sep = "_",remove = F) %>%
      mutate(thermal.building.service.input = paste0(thermal.building.service.input,"_",group)) %>%
      select(LEVEL2_DATA_NAMES[["ThermalServiceSatiation"]]) %>%
      bind_rows(L244.ThermalServiceSatiation_EUR %>%
                  filter(grepl("comm",gcam.consumer)))

    L244.ThermalServiceImpedance_EUR<-L244.ThermalServiceImpedance_EUR %>%
      filter(grepl("resid",gcam.consumer)) %>%
      separate(gcam.consumer,c("adj","group"), sep = "_",remove = F) %>%
      mutate(thermal.building.service.input = paste0(thermal.building.service.input,"_",group)) %>%
      select(LEVEL2_DATA_NAMES[["ThermalServiceImpedance"]]) %>%
      bind_rows(L244.ThermalServiceImpedance_EUR %>%
                  filter(grepl("comm",gcam.consumer)))

    L244.ThermalServiceAdder_EUR<-L244.ThermalServiceAdder_EUR %>%
      filter(grepl("resid",gcam.consumer)) %>%
      separate(gcam.consumer,c("adj","group"), sep = "_",remove = F) %>%
      mutate(thermal.building.service.input = paste0(thermal.building.service.input,"_",group)) %>%
      select(LEVEL2_DATA_NAMES[["ThermalServiceAdder"]]) %>%
      bind_rows(L244.ThermalServiceAdder_EUR %>%
                  filter(grepl("comm",gcam.consumer)))

    L244.GenericBaseService_EUR<-L244.GenericBaseService_EUR %>%
      filter(grepl("resid",gcam.consumer)) %>%
      separate(gcam.consumer,c("adj","group"), sep = "_",remove = F) %>%
      mutate(building.service.input = paste0(building.service.input,"_",group)) %>%
      select(LEVEL2_DATA_NAMES[["GenericBaseService"]]) %>%
      bind_rows(L244.GenericBaseService_EUR %>%
                  filter(grepl("comm",gcam.consumer)))

    L244.GenericServiceCoef_EUR<-L244.GenericServiceCoef_EUR %>%
      ungroup() %>%
      filter(grepl("resid",gcam.consumer)) %>%
      separate(gcam.consumer,c("adj","group"), sep = "_",remove = F) %>%
      mutate(building.service.input = paste0(building.service.input,"_",group)) %>%
      select(LEVEL2_DATA_NAMES[["GenericServiceCoef"]]) %>%
      bind_rows(L244.GenericServiceCoef_EUR %>%
                  filter(grepl("comm",gcam.consumer)))

    L244.GenericServiceSatiation_EUR<-L244.GenericServiceSatiation_EUR %>%
      ungroup() %>%
      filter(grepl("resid",gcam.consumer)) %>%
      separate(gcam.consumer,c("adj","group"), sep = "_",remove = F) %>%
      mutate(building.service.input = paste0(building.service.input,"_",group)) %>%
      select(LEVEL2_DATA_NAMES[["GenericServiceSatiation"]]) %>%
      bind_rows(L244.GenericServiceSatiation_EUR %>%
                  filter(grepl("comm",gcam.consumer)))

    L244.GenericServiceImpedance_EUR<-L244.GenericServiceImpedance_EUR %>%
      ungroup() %>%
      filter(grepl("resid",gcam.consumer)) %>%
      separate(gcam.consumer,c("adj","group"), sep = "_",remove = F) %>%
      mutate(building.service.input = paste0(building.service.input,"_",group)) %>%
      select(LEVEL2_DATA_NAMES[["GenericServiceImpedance"]]) %>%
      bind_rows(L244.GenericServiceImpedance_EUR %>%
                  filter(grepl("comm",gcam.consumer)))

    L244.GenericServiceAdder_EUR<-L244.GenericServiceAdder_EUR %>%
      filter(grepl("resid",gcam.consumer)) %>%
      separate(gcam.consumer,c("adj","group"), sep = "_",remove = F) %>%
      mutate(building.service.input = paste0(building.service.input,"_",group)) %>%
      select(LEVEL2_DATA_NAMES[["GenericServiceAdder"]]) %>%
      bind_rows(L244.GenericServiceAdder_EUR %>%
                  filter(grepl("comm",gcam.consumer)))

    #------------------------------------------------------
    # Write the service prices in final calibration year
    # These will be used in the cpp files to compute the adjustment parameter that will account for the difference between read and calculated service prices

    L244.GenericServicePrice_EUR<- L144.prices_bld_EUR %>%
      filter(market %in% generic_services) %>%
      filter(year == MODEL_FINAL_BASE_YEAR) %>%
      rename(building.service.input = market) %>%
      filter(grepl("resid",building.service.input)) %>%
      repeat_add_columns(tibble(gcam.consumer = unique(A44.gcam_consumer_resid$gcam.consumer))) %>%
      left_join_error_no_match(A44.gcam_consumer_resid %>% select(gcam.consumer,nodeInput,building.node.input), by = "gcam.consumer") %>%
      separate(gcam.consumer,c("adj","group"), sep = "_",remove = F) %>%
      mutate(building.service.input = paste0(building.service.input,"_",group)) %>%
      select(-adj,-group) %>%
      bind_rows(L144.prices_bld_EUR %>%
                  filter(market %in% generic_services) %>%
                  filter(year == MODEL_FINAL_BASE_YEAR) %>%
                  rename(building.service.input = market) %>%
                  filter(grepl("comm",building.service.input)) %>%
                  repeat_add_columns(tibble(gcam.consumer = unique(A44.gcam_consumer_comm$gcam.consumer))) %>%
                  left_join_error_no_match(A44.gcam_consumer_comm %>% select(gcam.consumer,nodeInput,building.node.input), by = "gcam.consumer")) %>%
      select(LEVEL2_DATA_NAMES[["GenericServicePrice"]])


    L244.ThermalServicePrice_EUR<- L144.prices_bld_EUR %>%
      filter(market %in% thermal_services) %>%
      filter(year == MODEL_FINAL_BASE_YEAR) %>%
      rename(thermal.building.service.input = market) %>%
      filter(grepl("resid",thermal.building.service.input)) %>%
      repeat_add_columns(tibble(gcam.consumer = unique(A44.gcam_consumer_resid$gcam.consumer))) %>%
      left_join_error_no_match(A44.gcam_consumer_resid %>% select(gcam.consumer,nodeInput,building.node.input), by = "gcam.consumer") %>%
      separate(gcam.consumer,c("adj","group"), sep = "_",remove = F) %>%
      mutate(thermal.building.service.input = paste0(thermal.building.service.input,"_",group)) %>%
      select(-adj,-group) %>%
      bind_rows(L144.prices_bld_EUR %>%
                  filter(market %in% thermal_services) %>%
                  filter(year == MODEL_FINAL_BASE_YEAR) %>%
                  rename(thermal.building.service.input = market) %>%
                  filter(grepl("comm",thermal.building.service.input)) %>%
                  repeat_add_columns(tibble(gcam.consumer = unique(A44.gcam_consumer_comm$gcam.consumer))) %>%
                  left_join_error_no_match(A44.gcam_consumer_comm %>% select(gcam.consumer,nodeInput,building.node.input), by = "gcam.consumer")) %>%
      select(LEVEL2_DATA_NAMES[["ThermalServicePrice"]])

    #------------------------------------------------------
    # Finally, calculate the base year service density
    # This density will be used in case it gets negative when adding the bias adder coefficient
    L244.GenericBaseDens_EUR<-L244.GenericBaseService_EUR %>%
      filter(year == MODEL_FINAL_BASE_YEAR) %>%
      left_join_error_no_match(L244.Floorspace_EUR, by = c("region", "gcam.consumer", "nodeInput", "building.node.input", "year")) %>%
      mutate(base.density = base.service / base.building.size) %>%
      replace_na(list(base.density = 0)) %>%
      select(LEVEL2_DATA_NAMES[["GenericBaseDens"]])

    L244.ThermalBaseDens_EUR<-L244.ThermalBaseService_EUR %>%
      filter(year == MODEL_FINAL_BASE_YEAR) %>%
      left_join_error_no_match(L244.Floorspace_EUR, by = c("region", "gcam.consumer", "nodeInput", "building.node.input", "year")) %>%
      mutate(base.density = base.service / base.building.size) %>%
      replace_na(list(base.density = 0)) %>%
      select(LEVEL2_DATA_NAMES[["ThermalBaseDens"]])

    #------------------------------------------------------
    # Finally, I need to create some GenericShares and Thermal shares by sector for the emissions

    L244.GenericShares_EUR <- L244.GenericBaseService_hh_EUR %>%
      group_by(region, year, nodeInput, building.node.input, building.service.input) %>%
      mutate(agg_value = sum(base.service)) %>%
      ungroup() %>%
      mutate(gen_share = base.service/agg_value) %>%
      replace_na(list(gen_share = 0)) %>%
      # Check
      group_by(region,nodeInput,building.node.input,building.service.input,year) %>%
      mutate(agg_gen_share = sum(gen_share)) %>%
      ungroup() %>%
      select(-base.service, -agg_value)

    L244.ThermalShares_EUR <-  L244.ThermalBaseService_hh_EUR %>%
      group_by(region, year, nodeInput, building.node.input, thermal.building.service.input) %>%
      mutate(agg_value = sum(base.service)) %>%
      ungroup() %>%
      mutate(thermal_share = base.service/agg_value) %>%
      replace_na(list(thermal_share = 0)) %>%
      # Check
      group_by(region,nodeInput,building.node.input,thermal.building.service.input,year) %>%
      mutate(agg_thermal_share = sum(thermal_share)) %>%
      ungroup() %>%
      select(-base.service, -agg_value)


    #===================================================
    # Produce outputs
    L244.SubregionalShares_EUR %>%
      add_title("Subregional population and income shares") %>%
      add_units("Unitless") %>%
      add_comments("A44.gcam_consumer_EUR written to all regions") %>%
      add_comments("subregional.population.share and subregional.income.share set to 1") %>%
      add_legacy_name("L244.SubregionalShares_EUR") %>%
      add_precursors("common/GCAM_region_names", "gcam-europe/A44.gcam_consumer_EUR",
                     "L106.income_distributions", "L101.Pop_thous_R_Yh", "L102.pcgdp_thous90USD_Scen_R_Y") ->
      L244.SubregionalShares_EUR

    L244.PriceExp_IntGains_EUR %>%
      add_title("Price exponent on floorspace and naming of internal gains trial markets") %>%
      add_units("Unitless") %>%
      add_comments("A44.gcam_consumer_EUR written to all regions") %>%
      add_legacy_name("L244.PriceExp_IntGains_EUR") %>%
      add_precursors("common/GCAM_region_names", "gcam-europe/A44.gcam_consumer_EUR")->
      L244.PriceExp_IntGains_EUR

    L244.Floorspace_EUR %>%
      add_title("Base year floorspace") %>%
      add_units("billion m2") %>%
      add_comments("Values taken from L144.flsp_bm2_R_res_Yh_EUR and L144.flsp_bm2_R_comm_Yh_EUR") %>%
      add_legacy_name("L244.Floorspace_EUR") %>%
      add_precursors("common/GCAM_region_names", "gcam-europe/A44.gcam_consumer_EUR",
                     "L144.flsp_bm2_R_res_Yh_EUR", "L144.flsp_bm2_R_comm_Yh_EUR") ->
      L244.Floorspace_EUR

    L244.DemandFunction_serv_EUR %>%
      add_title("Demand function for building service") %>%
      add_units("NA") %>%
      add_comments("A44.demandFn_serv_EUR written to all regions") %>%
      add_comments("can be multiple lines") %>%
      add_legacy_name("L244.DemandFunction_serv_EUR") %>%
      add_precursors("common/GCAM_region_names", "gcam-europe/A44.demandFn_serv_EUR")->
      L244.DemandFunction_serv_EUR

    L244.DemandFunction_flsp_EUR %>%
      add_title("Demand function for building floorspace") %>%
      add_units("NA") %>%
      add_comments("A44.demandFn_flsp_EUR written to all regions") %>%
      add_comments("can be multiple lines") %>%
      add_legacy_name("L244.DemandFunction_flsp_EUR") %>%
      add_precursors("common/GCAM_region_names", "gcam-europe/A44.demandFn_flsp_EUR") ->
      L244.DemandFunction_flsp_EUR

    L244.Satiation_flsp_EUR %>%
      add_title("Floorspace demand satiation") %>%
      add_units("Million squared meters per capita") %>%
      add_comments("Values from A44.satiation_flsp added to A44.gcam_consumer_EUR written to all regions") %>%
      add_legacy_name("L244.Satiation_flsp_EUR") %>%
      add_precursors("energy/A44.satiation_flsp", "gcam-europe/A44.gcam_consumer_EUR", "common/GCAM_region_names", "energy/A_regions") ->
      L244.Satiation_flsp_EUR

    L244.SatiationAdder_EUR %>%
      add_title("Satiation adders in floorspace demand function") %>%
      add_units("Unitless") %>%
      add_comments("Satiation adder compute using satiation level, per-capita GDP and per-capita floorsapce") %>%
      add_legacy_name("L244.SatiationAdder_EUR") %>%
      add_precursors("energy/A44.satiation_flsp", "gcam-europe/A44.gcam_consumer_EUR", "common/GCAM_region_names", "energy/A_regions",
                     "L102.pcgdp_thous90USD_Scen_R_Y", "L101.Pop_thous_R_Yh",
                     "L144.flsp_bm2_R_res_Yh_EUR", "L144.flsp_bm2_R_comm_Yh_EUR") ->
      L244.SatiationAdder_EUR

    L244.Satiation_impedance_EUR %>%
      add_title("Floorspace satiation impedance") %>%
      add_units("Unitless") %>%
      add_comments("Calibrated in the DS for flexibility with multiple consumer groups") %>%
      add_legacy_name("L244.Satiation_impedance_EUR") %>%
      add_precursors("energy/A44.satiation_flsp", "gcam-europe/A44.gcam_consumer_EUR", "common/GCAM_region_names", "energy/A_regions",
                     "L102.pcgdp_thous90USD_Scen_R_Y", "L101.Pop_thous_R_Yh",
                     "L144.flsp_bm2_R_res_Yh_EUR", "L144.flsp_bm2_R_comm_Yh_EUR") ->
      L244.Satiation_impedance_EUR

    L244.GompFnParam_EUR %>%
      add_title("Parameters for the floorspace Gompertz function") %>%
      add_units("Unitless") %>%
      add_comments("Computed offline based on data from RECS and IEA") %>%
      add_legacy_name("L244.GompFnParam_EUR") %>%
      add_precursors("common/GCAM_region_names",
                     "L144.flsp_param_EUR",
                     "L102.pcgdp_thous90USD_Scen_R_Y", "L101.Pop_thous_R_Yh",
                     "L144.flsp_bm2_R_res_Yh_EUR", "L144.hab_land_flsp_fin_EUR",
                     "L106.income_distributions") ->
      L244.GompFnParam_EUR

    L244.ThermalBaseService_EUR %>%
      add_title("Historical building heating and cooling energy output") %>%
      add_units("EJ/yr") %>%
      add_comments("L144.base_service_EJ_serv_EUR rounded and renamed") %>%
      add_legacy_name("L244.ThermalBaseService_EUR") %>%
      add_precursors("gcam-europe/A44.internal_gains_EUR", "gcam-europe/A44.sector_EUR",
                     "L144.base_service_EJ_serv_EUR", "L144.base_service_EJ_serv_hh_EUR",
                     "gcam-europe/calibrated_techs_bld_det_EUR", "common/GCAM_region_names",
                     "L106.income_distributions") ->
      L244.ThermalBaseService_EUR

    L244.GenericBaseService_EUR %>%
      add_title("Historical building `other` energy output") %>%
      add_units("EJ/yr") %>%
      add_comments("L144.base_service_EJ_serv_EUR rounded and renamed") %>%
      add_legacy_name("L244.GenericBaseService_EUR") %>%
      add_precursors("gcam-europe/A44.internal_gains_EUR", "gcam-europe/A44.sector_EUR",
                     "L144.base_service_EJ_serv_EUR", "L144.base_service_EJ_serv_hh_EUR",
                     "gcam-europe/calibrated_techs_bld_det_EUR", "common/GCAM_region_names",
                     "L106.income_distributions") ->
      L244.GenericBaseService_EUR

    L244.ThermalServiceSatiation_EUR %>%
      add_title("Satiation levels for thermal building services") %>%
      add_units("EJ/billion m2 floorspace") %>%
      add_comments("For DEU, calculate satiation level as base year service / base year floorspace times multiplier") %>%
      add_comments("DEU values written to all regions, which are multiplied by ratio of degree days in each region to degree days in DEU") %>%
      add_comments("then we make sure that no satiation level is below base year service per floorspace") %>%
      add_legacy_name("L244.ThermalServiceSatiation_EUR") %>%
      add_precursors("L144.base_service_EJ_serv_EUR", "gcam-europe/calibrated_techs_bld_det_EUR", "common/GCAM_region_names",
                     "L144.flsp_bm2_R_res_Yh_EUR", "L144.flsp_bm2_R_comm_Yh_EUR", "gcam-europe/A44.demand_satiation_mult_EUR",
                     "L143.HDDCDD_scen_R_Y_EUR", "gcam-europe/A44.internal_gains_EUR", "gcam-europe/A44.sector_EUR", "gcam-europe/A44.gcam_consumer_EUR") ->
      L244.ThermalServiceSatiation_EUR

    L244.GenericServiceSatiation_EUR %>%
      add_title("Satiation levels for non-thermal building services") %>%
      add_units("EJ/billion m2 floorspace") %>%
      add_comments("For DEU, calculate satiation level as base year service / base year floorspace times multiplier") %>%
      add_comments("DEU values written to all regions, then we make sure that no satiation level is below base year service per floorspace") %>%
      add_legacy_name("L244.GenericServiceSatiation_EUR") %>%
      add_precursors("L144.base_service_EJ_serv_EUR", "gcam-europe/calibrated_techs_bld_det_EUR", "common/GCAM_region_names",
                     "L144.flsp_bm2_R_res_Yh_EUR", "L144.flsp_bm2_R_comm_Yh_EUR", "gcam-europe/A44.demand_satiation_mult_EUR") ->
      L244.GenericServiceSatiation_EUR

    L244.GenericServiceImpedance_EUR %>%
      add_title("Satiation impedance for non-thermal building services") %>%
      add_units("Unitless") %>%
      add_comments("Calculated based on max (Model_Base_Years) at region level") %>%
      add_legacy_name("L244.GenericServiceImpedance_EUR") %>%
      add_precursors("L144.base_service_EJ_serv_EUR", "gcam-europe/calibrated_techs_bld_det_EUR", "common/GCAM_region_names",
                     "L144.flsp_bm2_R_res_Yh_EUR", "L144.flsp_bm2_R_comm_Yh_EUR", "gcam-europe/A44.demand_satiation_mult_EUR",
                     "L102.pcgdp_thous90USD_Scen_R_Y", "L101.Pop_thous_R_Yh","L144.prices_bld_EUR","L106.income_distributions") ->
      L244.GenericServiceImpedance_EUR

    L244.ThermalServiceImpedance_EUR %>%
      add_title("Satiation impedance for non-thermal building services") %>%
      add_units("Unitless") %>%
      add_comments("Calculated based on max (Model_Base_Years) at region level") %>%
      add_legacy_name("L244.ThermalServiceImpedance_EUR") %>%
      add_precursors("L144.base_service_EJ_serv_EUR", "gcam-europe/calibrated_techs_bld_det_EUR", "common/GCAM_region_names",
                     "L144.flsp_bm2_R_res_Yh_EUR", "L144.flsp_bm2_R_comm_Yh_EUR", "gcam-europe/A44.demand_satiation_mult_EUR",
                     "L102.pcgdp_thous90USD_Scen_R_Y", "L101.Pop_thous_R_Yh","L144.prices_bld_EUR","L106.income_distributions",
                     "L143.HDDCDD_scen_R_Y_EUR","L144.shell_eff_R_Y_EUR", "L144.internal_gains_EUR") ->
      L244.ThermalServiceImpedance_EUR

    L244.GenericServiceAdder_EUR %>%
      add_title("Bias-correction for non-thermal building services") %>%
      add_units("Unitless") %>%
      add_comments("Calculated based on max (Model_Base_Years) at region level") %>%
      add_legacy_name("L244.GenericServiceImpedance_EUR") %>%
      add_precursors("L144.base_service_EJ_serv_EUR", "gcam-europe/calibrated_techs_bld_det_EUR", "common/GCAM_region_names",
                     "L144.flsp_bm2_R_res_Yh_EUR", "L144.flsp_bm2_R_comm_Yh_EUR", "gcam-europe/A44.demand_satiation_mult_EUR",
                     "L102.pcgdp_thous90USD_Scen_R_Y", "L101.Pop_thous_R_Yh","L144.prices_bld_EUR","L106.income_distributions") ->
      L244.GenericServiceAdder_EUR

    L244.ThermalServiceAdder_EUR %>%
      add_title("Bias-correction thermal building services") %>%
      add_units("Unitless") %>%
      add_comments("Calculated based on max (Model_Base_Years) at region level") %>%
      add_legacy_name("L244.ThermalServiceAdder_EUR") %>%
      add_precursors("L144.base_service_EJ_serv_EUR", "gcam-europe/calibrated_techs_bld_det_EUR", "common/GCAM_region_names",
                     "L144.flsp_bm2_R_res_Yh_EUR", "L144.flsp_bm2_R_comm_Yh_EUR", "gcam-europe/A44.demand_satiation_mult_EUR",
                     "L102.pcgdp_thous90USD_Scen_R_Y", "L101.Pop_thous_R_Yh","L144.prices_bld_EUR","L106.income_distributions",
                     "L143.HDDCDD_scen_R_Y_EUR","L144.shell_eff_R_Y_EUR", "L144.internal_gains_EUR") ->
      L244.ThermalServiceAdder_EUR

    L244.GenericServiceCoef_EUR %>%
      add_title("Coef paramter for thermal building services") %>%
      add_comments("It is zero if no multiple consumers are implemented") %>%
      add_units("Unitless") %>%
      add_legacy_name("L244.GenericServiceCoef_EUR") %>%
      add_precursors("L144.base_service_EJ_serv_EUR", "L144.flsp_bm2_R_res_Yh_EUR", "L144.flsp_bm2_R_comm_Yh_EUR", "gcam-europe/A44.demand_satiation_mult_EUR",
                     "L102.pcgdp_thous90USD_Scen_R_Y", "L101.Pop_thous_R_Yh","L144.prices_bld_EUR",
                     "L144.shell_eff_R_Y_EUR","L144.internal_gains_EUR", "L143.HDDCDD_scen_R_Y_EUR") ->
      L244.GenericServiceCoef_EUR

    L244.ThermalServiceCoef_EUR %>%
      add_title("Coef paramter for thermal building services") %>%
      add_comments("It is zero if no multiple consumers are implemented") %>%
      add_units("Unitless") %>%
      add_legacy_name("L244.ThermalServiceCoef_EUR") %>%
      add_precursors("L144.base_service_EJ_serv_EUR", "L144.flsp_bm2_R_res_Yh_EUR", "L144.flsp_bm2_R_comm_Yh_EUR", "gcam-europe/A44.demand_satiation_mult_EUR",
                     "L102.pcgdp_thous90USD_Scen_R_Y", "L101.Pop_thous_R_Yh","L144.prices_bld_EUR",
                     "L144.shell_eff_R_Y_EUR","L144.internal_gains_EUR", "L143.HDDCDD_scen_R_Y_EUR") ->
      L244.ThermalServiceCoef_EUR

    L244.Intgains_scalar_EUR %>%
      add_title("Scalers relating internal gain energy to increased/reduced cooling/heating demands") %>%
      add_units("Unitless") %>%
      add_comments("DEU base scalar assumption multiplied by ratio of degree days to DEU degree days") %>%
      add_legacy_name("L244.Intgains_scalar_EUR") %>%
      same_precursors_as(L244.ThermalServiceSatiation_EUR) ->
      L244.Intgains_scalar_EUR

    L244.ShellConductance_bld_EUR %>%
      add_title("Shell conductance (inverse of shell efficiency)") %>%
      add_units("Unitless") %>%
      add_comments("Shell conductance from L144.shell_eff_R_Y_EUR") %>%
      add_legacy_name("L244.ShellConductance_bld_EUR") %>%
      add_precursors("L144.shell_eff_R_Y_EUR", "common/GCAM_region_names",
                     "gcam-europe/A44.gcam_consumer_EUR", "L106.income_distributions",
                     "L102.pcgdp_thous90USD_Scen_R_Y", "L101.Pop_thous_R_Yh") ->
      L244.ShellConductance_bld_EUR

    L244.Supplysector_bld_EUR %>%
      add_title("Supplysector info for buildings") %>%
      add_units("NA") %>%
      add_comments("A44.sector_EUR written to all regions") %>%
      add_legacy_name("L244.Supplysector_bld_EUR") %>%
      add_precursors("gcam-europe/A44.sector_EUR", "common/GCAM_region_names") ->
      L244.Supplysector_bld_EUR

    L244.FinalEnergyKeyword_bld_EUR %>%
      add_title("Supply sector keywords for detailed building sector") %>%
      add_units("NA") %>%
      add_comments("A44.sector_EUR written to all regions") %>%
      add_legacy_name("L244.FinalEnergyKeyword_bld_EUR") %>%
      same_precursors_as(L244.Supplysector_bld_EUR) ->
      L244.FinalEnergyKeyword_bld_EUR


    if(exists("L244.SubsectorShrwt_bld_EUR")) {
      if (!is.null(L244.SubsectorShrwt_bld_EUR)) {
        L244.SubsectorShrwt_bld_EUR %>%
          add_title("Subsector shareweights for building sector") %>%
          add_units("Unitless") %>%
          add_comments("Final year of the heat pump interpolation rules") %>%
          add_legacy_name("L244.SubsectorShrwt_bld_EUR") %>%
          add_precursors("gcam-europe/A44.subsector_interp_heatpump_EUR", "common/GCAM_region_names", "L144.end_use_eff_EUR")  ->
          L244.SubsectorShrwt_bld_EUR
      } else {
        missing_data() %>%
          add_legacy_name("L244.SubsectorShrwt_bld_EUR") ->
          L244.SubsectorShrwt_bld_EUR
      }
    } else {
      missing_data() %>%
        add_legacy_name("L244.SubsectorShrwt_bld_EUR") ->
        L244.SubsectorShrwt_bld_EUR
    }

    if(exists("L244.SubsectorShrwtFllt_bld_EUR")) {
      L244.SubsectorShrwtFllt_bld_EUR %>%
        add_title("Subsector shareweights for building sector") %>%
        add_units("Unitless") %>%
        add_comments("A44.subsector_shrwt_EUR written to all regions") %>%
        add_legacy_name("L244.SubsectorShrwtFllt_bld_EUR") %>%
        add_precursors("gcam-europe/A44.subsector_shrwt_EUR", "common/GCAM_region_names", "L144.end_use_eff_EUR")  ->
        L244.SubsectorShrwtFllt_bld_EUR
    } else {
      missing_data() %>%
        add_legacy_name("L244.SubsectorShrwtFllt_bld_EUR") ->
        L244.SubsectorShrwtFllt_bld_EUR
    }

    if(exists("L244.SubsectorInterp_bld_EUR")) {
      L244.SubsectorInterp_bld_EUR %>%
        add_title("Subsector shareweight interpolation for building sector") %>%
        add_units("NA") %>%
        add_comments("A44.subsector_interp_EUR written to all regions") %>%
        add_legacy_name("L244.SubsectorInterp_bld_EUR") %>%
        add_precursors("gcam-europe/A44.subsector_interp_EUR", "common/GCAM_region_names", "L144.end_use_eff_EUR",
                       "gcam-europe/A44.subsector_interp_heatpump_EUR")  ->
        L244.SubsectorInterp_bld_EUR
    } else {
      missing_data() %>%
        add_legacy_name("L244.SubsectorInterp_bld_EUR") ->
        L244.SubsectorInterp_bld_EUR
    }

    if(exists("L244.SubsectorInterpTo_bld_EUR")) {
      if (!is.null(L244.SubsectorInterpTo_bld_EUR)) {
        L244.SubsectorInterpTo_bld_EUR %>%
          add_title("Subsector shareweight interpolation for building sector") %>%
          add_units("NA") %>%
          add_comments("A44.subsector_interp_EUR written to all regions") %>%
          add_legacy_name("L244.SubsectorInterpTo_bld_EUR") %>%
          add_precursors("gcam-europe/A44.subsector_interp_EUR", "common/GCAM_region_names", "L144.end_use_eff_EUR",
                         "gcam-europe/A44.subsector_interp_heatpump_EUR")  ->
          L244.SubsectorInterpTo_bld_EUR
      } else {
        missing_data() %>%
          add_legacy_name("L244.SubsectorInterpTo_bld_EUR") ->
          L244.SubsectorInterpTo_bld_EUR
      }
    } else {
      missing_data() %>%
        add_legacy_name("L244.SubsectorInterpTo_bld_EUR") ->
        L244.SubsectorInterpTo_bld_EUR
    }

    L244.SubsectorLogit_bld_EUR %>%
      add_title("Subsector logit exponents of building sector") %>%
      add_units("Unitless") %>%
      add_comments("A44.subsector_logit_EUR written to all regions") %>%
      add_legacy_name("L244.SubsectorLogit_bld_EUR") %>%
      add_precursors("gcam-europe/A44.subsector_logit_EUR", "common/GCAM_region_names", "L144.end_use_eff_EUR") ->
      L244.SubsectorLogit_bld_EUR

    L244.FuelPrefElast_bld_EUR %>%
      add_title("Fuel preference elasticities for buildings") %>%
      add_units("Unitless") %>%
      add_comments("A44.fuelprefElasticity_EUR written to all regions") %>%
      add_legacy_name("L244.FuelPrefElast_bld_EUR") %>%
      add_precursors("gcam-europe/A44.fuelprefElasticity_EUR", "common/GCAM_region_names", "L144.end_use_eff_EUR") ->
      L244.FuelPrefElast_bld_EUR

    L244.StubTech_bld_EUR %>%
      add_title("Identification of stub technologies for buildings") %>%
      add_units("NA") %>%
      add_comments("Technologies from L144.end_use_eff_EUR") %>%
      add_legacy_name("L244.StubTech_bld_EUR") %>%
      add_precursors("L144.end_use_eff_EUR") ->
      L244.StubTech_bld_EUR

    L244.StubTechEff_bld_EUR %>%
      add_title("Assumed efficiencies of buildings technologies") %>%
      add_units("Unitless efficiency") %>%
      add_comments("Efficiencies taken from L144.end_use_eff_EUR") %>%
      add_legacy_name("L244.StubTechEff_bld_EUR") %>%
      add_precursors("L144.end_use_eff_EUR", "common/GCAM_region_names", "gcam-europe/calibrated_techs_bld_det_EUR") ->
      L244.StubTechEff_bld_EUR

    L244.StubTechCalInput_bld_EUR %>%
      add_title("Calibrated energy consumption by buildings technologies") %>%
      add_units("calibrated.value: EJ; shareweights: Unitless") %>%
      add_comments("Calibrated values directly from L144.in_EJ_R_bld_serv_tech_F_Yh_EUR") %>%
      add_comments("Shareweights are 1 if subsector/technology total is non-zero, 0 otherwise") %>%
      add_legacy_name("L244.StubTechCalInput_bld_EUR") %>%
      add_precursors("L144.in_EJ_R_bld_serv_tech_F_Yh_EUR", "common/GCAM_region_names", "gcam-europe/calibrated_techs_bld_det_EUR") ->
      L244.StubTechCalInput_bld_EUR

    L244.StubTechIntGainOutputRatio_EUR %>%
      add_title("Output ratios of internal gain energy from non-thermal building services") %>%
      add_units("Unitless output ratio") %>%
      add_comments("Values from L144.internal_gains_EUR") %>%
      add_legacy_name("L244.StubTechIntGainOutputRatio_EUR") %>%
      add_precursors("L144.internal_gains_EUR", "common/GCAM_region_names",
                     "gcam-europe/calibrated_techs_bld_det_EUR", "gcam-europe/A44.gcam_consumer_EUR") ->
      L244.StubTechIntGainOutputRatio_EUR

    L244.GlobalTechShrwt_bld_EUR %>%
      add_title("Default shareweights for global building technologies") %>%
      add_units("Unitless") %>%
      add_comments("Values interpolated from A44.globaltech_shrwt_EUR") %>%
      add_legacy_name("L244.GlobalTechShrwt_bld_EUR") %>%
      add_precursors("gcam-europe/A44.globaltech_shrwt_EUR") ->
      L244.GlobalTechShrwt_bld_EUR

    L244.GlobalTechInterp_bld_EUR %>%
      add_title("Technology shareweight interpolation for heatpump building technologies") %>%
      add_units("Unitless") %>%
      add_comments("fills out model years in A44.globaltech_interp_EUR") %>%
      add_legacy_name("L244.GlobalTechInterp_bld_EUR") %>%
      add_precursors("gcam-europe/A44.globaltech_interp_EUR") ->
      L244.GlobalTechInterp_bld_EUR

    L244.PrimaryRenewKeyword_bld_EUR %>%
      add_title("Keywords of building renewable electric technologies") %>%
      add_units("NA") %>%
      add_comments("Identify Keywords of building renewable electric technologies for all model years") %>%
      add_comments("can be multiple lines") %>%
      add_legacy_name("L244.PrimaryRenewKeyword_bld_EUR") %>%
      add_precursors("gcam-europe/A44.globaltech_keyword_EUR") ->
      L244.PrimaryRenewKeyword_bld_EUR

    L244.GlobalTechCost_bld_EUR %>%
      add_title("Non-fuel costs of global building technologies") %>%
      add_units("1975$/GJ-service") %>%
      add_comments("Costs from L144.NEcost_75USDGJ_EUR expanded to model years") %>%
      add_legacy_name("L244.GlobalTechCost_bld_EUR") %>%
      add_precursors("L144.NEcost_75USDGJ_EUR") ->
      L244.GlobalTechCost_bld_EUR

    L244.GenericTradFuelParams_EUR %>%
      add_title("Coefficients for the estimation of trad services: generic services") %>%
      add_units("Unitless") %>%
      add_comments("Calculated using pc_thous") %>%
      add_legacy_name("L244.GenericTradFuelParams_EUR") %>%
      add_precursors("common/GCAM_region_names", "L144.base_service_EJ_serv_fuel_EUR",
                     "L102.pcgdp_thous90USD_Scen_R_Y", "L144.prices_bld_EUR",
                     "L144.flsp_bm2_R_res_Yh_EUR", "L106.income_distributions") ->
      L244.GenericTradFuelParams_EUR

    L244.ThermalTradFuelParams_EUR %>%
      add_title("Coefficients for the estimation of trad services: generic services") %>%
      add_units("Unitless") %>%
      add_comments("Calculated using pc_thous") %>%
      add_legacy_name("L244.ThermalTradFuelParams_EUR") %>%
      add_precursors("common/GCAM_region_names", "L144.base_service_EJ_serv_fuel_EUR",
                     "L102.pcgdp_thous90USD_Scen_R_Y", "L144.prices_bld_EUR",
                     "L144.flsp_bm2_R_res_Yh_EUR", "L106.income_distributions") ->
      L244.ThermalTradFuelParams_EUR

    L244.ThermalShares_EUR %>%
      add_title("Shares for allocate thermal services across income groups") %>%
      add_units("%") %>%
      add_comments("Calculated using pc_thous") %>%
      add_legacy_name("L244.ThermalShares_EUR") %>%
      add_precursors("common/GCAM_region_names", "L144.in_EJ_R_bld_serv_tech_F_Yh_EUR",
                     "L144.base_service_EJ_serv_hh_EUR", "gcam-europe/calibrated_techs_bld_det_EUR",
                     "L106.income_distributions") ->
      L244.ThermalShares_EUR

    L244.GenericShares_EUR %>%
      add_title("Shares for allocate generic services across income groups") %>%
      add_units("%") %>%
      add_comments("Calculated using pc_thous") %>%
      add_legacy_name("L244.GenericShares_EUR") %>%
      add_precursors("common/GCAM_region_names", "L144.in_EJ_R_bld_serv_tech_F_Yh_EUR",
                     "L144.base_service_EJ_serv_hh_EUR", "gcam-europe/calibrated_techs_bld_det_EUR",
                     "L106.income_distributions") ->
      L244.GenericShares_EUR

    L244.GlobalTechTrackCapital_bld_EUR %>%
      add_title("Convert non-energy inputs to track the annual capital investments.") %>%
      add_units(("Coefficients")) %>%
      add_comments("Track capital investments for purposes of macro economic calculations") %>%
      same_precursors_as(L244.GlobalTechCost_bld_EUR) ->
      L244.GlobalTechTrackCapital_bld_EUR

    L244.GlobalTechSCurve_bld_EUR %>%
      add_title("Retirement rates for building technologies") %>%
      add_units("annual rate") %>%
      add_comments("Lifetime, half.life and steepness from A44.globaltech_retirement_EUR") %>%
      add_legacy_name("L244.GlobalTechSCurve_bld_EUR") %>%
      add_precursors("gcam-europe/A44.globaltech_retirement_EUR",
                     "gcam-europe/A44.cost_efficiency_EUR",
                     "L106.income_distributions") ->
      L244.GlobalTechSCurve_bld_EUR

    L244.GlobalTechProfitShutdown_bld_EUR %>%
      add_title("Global tech profit shutdown decider and parameters") %>%
      add_units("Unitless, used to determine shape of the function defining the relationship between shutdown rate and profitability") %>%
      add_comments("Filters for any technologies that use a profit-based shutdown parameter") %>%
      add_legacy_name("L244.GlobalTechProfitShutdown_bld_EUR") %>%
      add_precursors("gcam-europe/A44.cost_efficiency_EUR",
                     "L106.income_distributions") ->
      L244.GlobalTechProfitShutdown_bld_EUR

    L244.GlobalTechLifetime_bld_EUR %>%
      add_title("Global tech lifetime for any technology with no retirement function") %>%
      add_units("Lifetime in years") %>%
      add_comments("Adds lifetime for all techs") %>%
      add_legacy_name("L244.GlobalTechLifetime_bld_EUR") %>%
      add_precursors("gcam-europe/A44.cost_efficiency_EUR",
                     "L106.income_distributions") ->
      L244.GlobalTechLifetime_bld_EUR

    if(exists("L244.DeleteGenericService_EUR")) {
      L244.DeleteGenericService_EUR %>%
        add_title("Removing non-existent services") %>%
        add_units("NA") %>%
        add_comments("Categories from L244.GenericBaseService_EUR with no base.service") %>%
        add_legacy_name("L244.DeleteGenericService_EUR") %>%
        same_precursors_as(L244.GenericBaseService_EUR) ->
        L244.DeleteGenericService_EUR
    } else {
      missing_data() %>%
        add_legacy_name("L244.DeleteGenericService_EUR") ->
        L244.DeleteGenericService_EUR
    }


    L244.DeleteThermalService_EUR %>%
      add_title("Removing non-existent thermal services") %>%
      add_units("NA") %>%
      add_comments("Categories from L244.ThermalBaseService_EUR with no base.service") %>%
      add_legacy_name("L244.DeleteThermalService_EUR") %>%
      same_precursors_as(L244.ThermalBaseService_EUR) ->
      L244.DeleteThermalService_EUR


    L244.GenericServicePrice_EUR %>%
      add_title("Final-base-year service prices") %>%
      add_units("$1975/GJ") %>%
      add_comments("Prices for generic services") %>%
      add_legacy_name("L244.GenericServicePrice_EUR") %>%
      add_precursors("common/GCAM_region_names", "L144.prices_bld_EUR",
                     "gcam-europe/A44.gcam_consumer_EUR") ->
      L244.GenericServicePrice_EUR

    L244.ThermalServicePrice_EUR %>%
      add_title("Final-base-year service prices") %>%
      add_units("$1975/GJ") %>%
      add_comments("Prices for thermal services") %>%
      add_legacy_name("L244.ThermalServicePrice_EUR") %>%
      add_precursors("common/GCAM_region_names", "L144.prices_bld_EUR",
                     "gcam-europe/A44.gcam_consumer_EUR") ->
      L244.ThermalServicePrice_EUR

    L244.GenericBaseDens_EUR %>%
      add_title("Final-base-year service density") %>%
      add_units("$1975/GJ") %>%
      add_comments("Service density for generic services") %>%
      add_legacy_name("L244.GenericBaseDens_EUR") %>%
      add_precursors("common/GCAM_region_names", "L144.base_service_EJ_serv_hh_EUR",
                     "gcam-europe/calibrated_techs_bld_det_EUR",
                     "L144.flsp_bm2_R_res_Yh_EUR", "L144.flsp_bm2_R_comm_Yh_EUR",
                     "L106.income_distributions") ->
      L244.GenericBaseDens_EUR

    L244.ThermalBaseDens_EUR %>%
      add_title("Final-base-year service density") %>%
      add_units("$1975/GJ") %>%
      add_comments("Service density for thermal services") %>%
      add_legacy_name("L244.ThermalBaseDens_EUR") %>%
      add_precursors("common/GCAM_region_names", "L144.base_service_EJ_serv_hh_EUR",
                     "gcam-europe/calibrated_techs_bld_det_EUR",
                     "L144.flsp_bm2_R_res_Yh_EUR", "L144.flsp_bm2_R_comm_Yh_EUR",
                     "L106.income_distributions") ->
      L244.ThermalBaseDens_EUR

    return_data(MODULE_OUTPUTS)

  } else {
    stop("Unknown command")
  }
}
