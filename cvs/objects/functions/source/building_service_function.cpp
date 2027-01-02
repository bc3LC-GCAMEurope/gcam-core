/*
* LEGAL NOTICE
* This computer software was prepared by Battelle Memorial Institute,
* hereinafter the Contractor, under Contract No. DE-AC05-76RL0 1830
* with the Department of Energy (DOE). NEITHER THE GOVERNMENT NOR THE
* CONTRACTOR MAKES ANY WARRANTY, EXPRESS OR IMPLIED, OR ASSUMES ANY
* LIABILITY FOR THE USE OF THIS SOFTWARE. This notice including this
* sentence must appear on any copies of this computer software.
* 
* EXPORT CONTROL
* User agrees that the Software will not be shipped, transferred or
* exported into any country or used in any manner prohibited by the
* United States Export Administration Act or any other applicable
* export laws, restrictions or regulations (collectively the "Export Laws").
* Export of the Software may require some form of license or other
* authority from the U.S. Government, and failure to obtain such
* export control license may result in criminal liability under
* U.S. laws. In addition, if the Software is identified as export controlled
* items under the Export Laws, User represents and warrants that User
* is not a citizen, or otherwise located within, an embargoed nation
* (including without limitation Iran, Syria, Sudan, Cuba, and North Korea)
*     and that User is not otherwise prohibited
* under the Export Laws from receiving the Software.
* 
* Copyright 2011 Battelle Memorial Institute.  All Rights Reserved.
* Distributed as open-source under the terms of the Educational Community 
* License version 2.0 (ECL 2.0). http://www.opensource.org/licenses/ecl2.php
* 
* For further details, see: http://www.globalchange.umd.edu/models/gcam/
*
*/


/*! 
* \file building_service_function.cpp
* \ingroup Objects
* \brief The BuildingServiceFunction class source file.
* \author Pralit Patel
* \author Jiyong Eom
*/

#include "util/base/include/definitions.h"
#include <string>
#include <vector>
#include <cmath>
#include <cassert>
#include <regex>


#include "functions/include/building_service_function.h"
#include "functions/include/iinput.h"
#include "functions/include/building_node_input.h"
#include "functions/include/building_service_input.h"
#include "functions/include/thermal_building_service_input.h"
#include "functions/include/satiation_demand_function.h"
#include "functions/include/function_utils.h"
#include "sectors/include/sector_utils.h"
#include "util/logger/include/ilogger.h"

using namespace std;

double BuildingServiceFunction::calcCoefficient( InputSet& input, double consumption, const gcamstr& aRegionName,
                            const gcamstr& sectorName, int period, double sigma, double IBT,
                            double capitalStock, const IInput* aParentInput ) const
{
     return 1;
}

double BuildingServiceFunction::calcDemand( InputSet& input, double consumption, const gcamstr& aRegionName,
                       const gcamstr& sectorName, const double population, int period,
                       double capitalStock, double alphaZero, double sigma, double IBT, const IInput* aParentInput ) const
{
    const regex coalPattern("coal", regex::nosubs | regex::optimize | regex::egrep);
    const regex TradBioPattern("TradBio", regex::nosubs | regex::optimize | regex::egrep);
    
    const double CVRT90 = FunctionUtils::DEFLATOR_1990_PER_DEFLATOR_1975(); // 1975 $ to 1990 $
    const BuildingNodeInput* buildingParentInput = static_cast<const BuildingNodeInput*>( aParentInput );
    // income is 1990 thousand $ and service price is 1975 $
    double income = buildingParentInput->getSubregionalIncome(aRegionName, period) * 1000 / CVRT90;
    const double floorSpace = buildingParentInput->getPhysicalDemand( period );
    const double internalGainsPerSqMeter = buildingParentInput->getInternalGains( aRegionName, period )
        / floorSpace;
    double totalDemand = 0;

    for( InputSet::iterator inputIter = input.begin(); inputIter != input.end(); ++inputIter ) {
        double demand = 0;
        // Guard against zero floorspace which happens for 1975 since no data was read in for
        // that period.
        if( floorSpace != 0 ) {
            // calculations for energy service
            // BuildingServiceInput and ThermalBuildingServiceInput are independent classes (both derive from
            // INestedInput), so the calculation is generic and it is called below with the actual type of the input.
            auto calcInputDemand = [&]( auto* buildingServiceInput ) {

            double thermalLoad = buildingServiceInput->calcThermalLoad( buildingParentInput, internalGainsPerSqMeter, period );
            double basePrice = buildingServiceInput->getServPriceBase();

            
            if (regex_search(buildingServiceInput->getName().get(), coalPattern)) {

                double CoalserviceDensity = calcServiceDensCoal(buildingServiceInput,  income, basePrice, aRegionName, period);

                demand = floorSpace * CoalserviceDensity;

               
            }
            else if (regex_search(buildingServiceInput->getName().get(), TradBioPattern)) {

                double TradBioserviceDensity = calcServiceDensTradBio(buildingServiceInput, income, basePrice, aRegionName, period);

                demand = floorSpace * TradBioserviceDensity;


            }
            else {
                
                double serviceDensity = calcServiceDensity(buildingServiceInput, income, basePrice, aRegionName, period);

                double biasadder = buildingServiceInput->getBiasAdder(period);
                double adjustedServiceDensity = (buildingServiceInput->getCoef() * thermalLoad * serviceDensity) + biasadder;


                // May need to make an adjustment in case of negative prices.
                if (adjustedServiceDensity < 0) {

                    adjustedServiceDensity = buildingServiceInput->getServBaseDens();

                // TODO - check if we want this chunk (Pralit adjustment tag GCAM-v8.3) instead of the 2 above lines
                // if (adjustedServiceDensity < (buildingServiceInput->getCoef() *
                //     thermalLoad *
                //     calcServiceDensity(buildingServiceInput, income, basePrice, aRegionName, scenario->getModeltime()->getFinalCalibrationPeriod())) +
                //     buildingServiceInput->getBiasAdder(scenario->getModeltime()->getFinalCalibrationPeriod())) {

                //     adjustedServiceDensity = calcServiceDensity(buildingServiceInput, income, basePrice, aRegionName, scenario->getModeltime()->getFinalCalibrationPeriod()) *
                //         thermalLoad * 
                //         buildingServiceInput->getCoef() +
                //         buildingServiceInput->getBiasAdder(scenario->getModeltime()->getFinalCalibrationPeriod());

                }


                    // Set the thermal load adjusted service density back into the input for reporting.
                    buildingServiceInput->setServiceDensity(adjustedServiceDensity, period);


                    demand = floorSpace * adjustedServiceDensity;



            }
            };

            if( ThermalBuildingServiceInput* thermalInput = dynamic_cast<ThermalBuildingServiceInput*>( *inputIter ) ) {
                calcInputDemand( thermalInput );
            }
            else if( BuildingServiceInput* serviceInput = dynamic_cast<BuildingServiceInput*>( *inputIter ) ) {
                calcInputDemand( serviceInput );
            }
            else {
                ILogger& mainLog = ILogger::getLogger( "main_log" );
                mainLog.setLevel( ILogger::SEVERE );
                mainLog << "Unexpected input type " << (*inputIter)->getXMLReportingName()
                        << " in BuildingServiceFunction for " << sectorName << " in " << aRegionName << endl;
                abort();
            }

        }

        else {

            demand = 0;
        }


        totalDemand += demand;
        (*inputIter)->setPhysicalDemand( demand, aRegionName, period );
    }
    return totalDemand;
}

double BuildingServiceFunction::calcLevelizedCost( const InputSet& aInputs, const gcamstr& aRegionName,
                         const gcamstr& aSectorName, int aPeriod, double aAlphaZero, double aSigma,
                         const IInput* aParentInput ) const
{
    return 1;
}



/*!
 * \brief Calculate the per square meter service density.
 * \param aBuildingServiceInput The service input for which to calculate the service density.
 * \param aIncome The converted 1975$ subregional income.
 * \param aRegionName The GCAM region name.
 * \param aPeriod The model period.
 * \return Service density.
 */
template<class ServiceInputType>
double BuildingServiceFunction::calcServiceDensity( ServiceInputType* aBuildingServiceInput,
                                                    const double aIncome,
                                                    const double aBasePrice,
                                                    const gcamstr& aRegionName,
                                                    const int aPeriod ) const
{
    const double PriceAdjustParam = 0;

    const double servicePrice = aBuildingServiceInput->getPricePaid(aRegionName, aPeriod);
    const double servicePriceFin = servicePrice + PriceAdjustParam;

    const double cappedPrice = max(servicePriceFin, SectorUtils::getDemandPriceThreshold());

    const double serviceAffordability = aIncome / cappedPrice;

    double serviceDensity = aBuildingServiceInput->getSatiationDemandFunction()->calcDemand( serviceAffordability );
    // May need to make an adjustment in case of negative prices.
    if(servicePriceFin < cappedPrice ) {
        serviceDensity = SectorUtils::adjustDemandForNegativePrice( serviceDensity, servicePriceFin);
    }
    return serviceDensity;

}

template<class ServiceInputType>
double BuildingServiceFunction::calcServiceDensCoal(ServiceInputType* aBuildingServiceInput,
                                                        const double aIncome,
                                                        const double aBasePrice,
                                                        const gcamstr& aRegionName,
                                                        const int aPeriod) const
{

    double Prelast = aBuildingServiceInput->getTradFuelPrelast();
    double Beta_1 = aBuildingServiceInput->getTradFuelb1();
    double Beta_2 = aBuildingServiceInput->getTradFuelb2();

    double biasadder = aBuildingServiceInput->getBiasAdder(aPeriod);


    const double PriceAdjustParam = 0;

    const double servicePrice = aBuildingServiceInput->getPricePaid(aRegionName, aPeriod);
    const double servicePriceFin = servicePrice + PriceAdjustParam;

    const double cappedPrice = max(servicePriceFin, SectorUtils::getDemandPriceThreshold());

    const double income_thous = aIncome / 1E3;
    const double log_income_thous = log(income_thous);
    const double log_price = log(cappedPrice);


    double serviceDensity = (exp(Beta_1 + Beta_2 * log_income_thous + Prelast * log_price)) + biasadder;


    // May need to make an adjustment in case of negative demand.
    if (serviceDensity < 0) {
        serviceDensity = 0;
    }

    // Also we need to adjust the demand to avoid problems when gdp per capita decreases (or income shares create problems).
    const double BaseDens = aBuildingServiceInput->getServBaseDens();

    serviceDensity = min(serviceDensity, BaseDens);

    return serviceDensity;

}

template<class ServiceInputType>
double BuildingServiceFunction::calcServiceDensTradBio(ServiceInputType* aBuildingServiceInput,
                                                          const double aIncome,
                                                          const double aBasePrice,
                                                          const gcamstr& aRegionName,
                                                          const int aPeriod) const
{

    double Prelast = aBuildingServiceInput->getTradFuelPrelast();
    double Beta_1 = aBuildingServiceInput->getTradFuelb1();
    double Beta_2 = aBuildingServiceInput->getTradFuelb2();

    double biasadder = aBuildingServiceInput->getBiasAdder(aPeriod);

    const double PriceAdjustParam = 0;

    const double servicePrice = aBuildingServiceInput->getPricePaid(aRegionName, aPeriod);
    const double servicePriceFin = servicePrice + PriceAdjustParam;

    const double cappedPrice = max(servicePriceFin, SectorUtils::getDemandPriceThreshold());

    const double income_thous = aIncome / 1E3;
    const double log_income_thous = log(income_thous);
    const double log_price = log(cappedPrice);

    double serviceDensity = (exp(Beta_1 + Beta_2 * log_income_thous + Prelast * log_price)) + biasadder;

   
    // May need to make an adjustment in case of negative demand.
    if (serviceDensity < 0) {
        serviceDensity = 0;
    }
 

    // Also we need to adjust the demand to avoid problems when gdp per capita decreases (or income shares create problems).
    const double BaseDens = aBuildingServiceInput->getServBaseDens();

    serviceDensity = min(serviceDensity, BaseDens);

    return serviceDensity;

}

