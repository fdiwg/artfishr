#'@name repartition_catch_effort
#'@title Redistribution of catch
#'@description
#'The function redistribute catch and effort estimate according to the number of vessels accounted for a lower than the stratification permits,
#'for example per region or per landing site assigned in \code{repart_var} or it could be gear type. This dimension must be available in the frame
#'survey details in an additional columns \code{active_vessels}
#'The function calculates the ratio of active vessels \code{fleet_engagement_number} per repartition zone (region, landing site...) and affects
#'the catch proportionally.
#'this founction use also the function \link{select_active_vessels}
#'
#'\strong{Active vessels}:
#'
#'The \code{active_vessels} can be either time-dependent,ie given by \code{year}/\code{month}, \code{year} only
#'or be atemporal, mainly depending on how and at which frequency the vessels census/survey is
#'operated in the country.
#'
#'An additional argument called \code{active_vessels_strategy} controls how to select  the \code{active_vessels} data in time, 
#'when this data is time-dependent. The \code{latest} strategy will select the latest data acquired in time, while the \code{closest} 
#'will select the closest data acquired in time, which could be data acquired after the effort data considered.
#'
#'As example, a vessel census is performed each five years, and data is available for 2007 and 2012. Effort data for 2011
#'needs to be computed. Which \code{active_vessels} data should be used? In case of a \code{latest} strategy, in 2011, 
#'the latest data available is 2007, so this one will be used. In the case of a \code{closest} strategy, in 2011, we used
#'the closest vessel data (ie 2012), assuming it betters characterizes the fleet engagement for the year considered.
#'

#'@param active_vessels active vessels object of class \link[tibble]{tibble}
#'@param report artfishr results of compute report
#'@param minor_strata stratification levels of the stratification design (in addition of fishing unit). Default is \code{NULL}
#'@param active_vessels_strategy The strategy to associate the active vessels to
#' the effort based on time. Active vessels period does not match necessarily the 
#' periods of data (effort, landings), and can be reported either by year or by year/month. 
#' This parameter let decide which methodology should be used to select the active vessels 
#' based on time. 
#' It can be either "latest" (taking the latest period), "closest" ie the closest active vessels
#' in time, after or before the data period. In case 2 periods before/after are equally closer,
#' the latest in time before the data period will be taken.
#'@return the catch and effort estimation by variable of repartition (region, landing site)
#'@export

repartition_catch_effort <- function(active_vessels, report,
                                     minor_strata = NULL,
                                     repart_var = "landing_site",
                                     active_vessels_strategy = "closest") {
  
  # 1. Grouping variables
  strata <- c("year", "month", minor_strata, "fishing_unit")
  strata <- strata[!is.na(strata)]
  
  # 2. reference periods (either years or year/month pairs)
  # used both for selection of active vessels based on time, and derivate join with AC
  ref_periods = if(all(is.na(active_vessels$month))){
    unique(active_vessels$year)
  }else{
    unique(as.Date(do.call(paste0, list(active_vessels$year, "-", sprintf("%02d", active_vessels$month), "-01"))))
  }
  
  # 3. use active vessels function to format active vessels
  AV = select_active_vessels(
    periods = ref_periods,
    active_vessels = active_vessels,
    active_vessels_strategy = active_vessels_strategy
  )
  
  # 4. Total number of vessels per fishing unit
  FU_tot <- AV %>%
    group_by(across(all_of(strata))) %>%
    summarise(
      FU_tot = sum(fleet_engagement_number, na.rm = TRUE),
      .groups = "drop"
    )
  
  # 5. Number of vessels per fishing unit and repartition variable
  FU_repart <- AV %>%
    group_by(across(all_of(c(strata, repart_var)))) %>%
    summarise(
      FU_repart = sum(fleet_engagement_number, na.rm = TRUE),
      .groups = "drop"
    ) %>%
    left_join(
      FU_tot,
      by = strata
    ) %>%
    mutate(
      ratio = FU_repart / FU_tot
    )
  
  # 6. Repartition catch and effort
  report <- report %>%
    left_join(
      FU_repart,
      by = strata
    ) %>%
    mutate(
      catch_nominal_landed_site = catch_nominal_landed * ratio,
      effort_nominal_site = effort_nominal * ratio
    )
  
  return(report)
}
