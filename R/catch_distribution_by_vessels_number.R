# ------------------------------------------------------------------------------------------------------------------------------------
# 1. Calculation: Repartition based on number of active vessels
# ------------------------------------------------------------------------------------------------------------------------------------

# Total number of vessel per fishing unit
FU_tot <- active_vessels %>%
  group_by(year, month, fishing_unit) %>%
  summarize(FU_tot = sum(fleet_engagement_number)) %>%
  ungroup()

# Number of vessel per fishing unit per region (get data from frame survey - here active vessels was prepared including region)
FU_repart <- active_vessels %>%
  group_by(year, month, landing_site, fishing_unit) %>%
  summarize(FU_repart = sum(fleet_engagement_number)) %>%
  ungroup()

# For each fishing unit the total number of vessel per region is retrieved
FU_repart$FU_tot <- FU_tot$FU_tot[match(paste0(FU_repart$year,"-",FU_repart$month,"-", FU_repart$fishing_unit), paste0(FU_tot$year,"-",FU_tot$month,"-", FU_tot$fishing_unit))]
# Ration of vessel per FU per Region
FU_repart$ratio<-FU_repart$FU_repart/FU_repart$FU_tot

report <- report %>%
  left_join(
    FU_repart,
    by = c("year", "month", "fishing_unit")
  )

report$catch_nominal_landed_site<-report$catch_nominal_landed*report$ratio
report$effort_nominal_site<-report$effort_nominal_landed*report$ratio

effort_by_site <- effort %>%
  group_by(year, month, landing_site, fishing_unit) %>%
  summarise(effort_nominal_site = sum(fleet_engagement_number))

# normalised format
estimate_extended <- report %>%
  left_join(
    effort_by_site,
    by = c("year", "month", "landing_site", "fishing_unit")
  )

# ------------------------------------------------------------------------------------------------------------------------------------
# 2. Test: repartition based on total effort (as we have for Bahrain the total effort with coast guard data) - No validated
# ------------------------------------------------------------------------------------------------------------------------------------

effort_by_site <- effort %>%
  group_by(year, month, landing_site, fishing_unit) %>%
  summarise(effort_nominal_site = sum(fleet_engagement_number))

effort_by_site <- effort_by_site %>%
  left_join(
    cpue,
    by = c("year", "month", "fishing_unit")
  )

effort_by_site$catch_nominal_landed_site<-effort_by_site$effort_nominal_site*effort_by_site$catch_cpue

tot_catch<- effort_by_site %>%
  group_by(year, month) %>%
  summarise(tot_catch = sum(catch_nominal_landed_site,na.rm = TRUE))

tot_catch2<- catch_estimate %>%
  group_by(year, month) %>%
  summarise(tot_catch = sum(catch_total_nominal_landed,na.rm = TRUE))

# results close but differet from catch_estimate
# Could be adapted for Bahrain, but more difficult to generalise

# ------------------------------------------------------------------------------------------------------------------------------------
# 3. Function of repartion by landing site (avec possibilité de minor_strata en plus)
# ------------------------------------------------------------------------------------------------------------------------------------


repartition_catch_effort <- function(active_vessels, report, minor_strata = NULL) {
  
  # Grouping variables
  group_vars <- c("year", "month", minor_strata, "fishing_unit")
  group_vars <- group_vars[!is.na(group_vars)]
  
  # 1. Total number of vessels per fishing unit
  FU_tot <- active_vessels %>%
    group_by(across(all_of(group_vars))) %>%
    summarise(
      FU_tot = sum(fleet_engagement_number, na.rm = TRUE),
      .groups = "drop"
    )
  
  # 2. Number of vessels per fishing unit and landing site
  FU_repart <- active_vessels %>%
    group_by(across(all_of(c(group_vars, "landing_site")))) %>%
    summarise(
      FU_repart = sum(fleet_engagement_number, na.rm = TRUE),
      .groups = "drop"
    ) %>%
    left_join(
      FU_tot,
      by = group_vars
    ) %>%
    mutate(
      ratio = FU_repart / FU_tot
    )
  
  # 3. Repartition catch and effort by landing site
  report <- report %>%
    left_join(
      FU_repart,
      by = group_vars
    ) %>%
    mutate(
      catch_nominal_landed_site = catch_nominal_landed * ratio,
      effort_nominal_site = effort_nominal * ratio
    )
  
  return(report)
}

# ------------------------------------------------------------------------------------------------------------------------------------
# 4. Function of repartion by landing site (with additional minor_strata en plus and reference period)
# ------------------------------------------------------------------------------------------------------------------------------------


repartition_catch_effort <- function(active_vessels, report, minor_strata = NULL) {
  
  # Grouping variables
  group_vars <- c("year", "month", minor_strata, "fishing_unit")
  group_vars <- group_vars[!is.na(group_vars)]
  
  # 1. Check the number of year/month combinations
  nb_periods <- active_vessels %>%
    distinct(year, month) %>%
    nrow()
  
  # If only one period is available, remove year and month
  # from the join variables
  if (nb_periods == 1) {
    join_vars <- setdiff(group_vars, c("year", "month"))
  } else {
    join_vars <- group_vars
  }
  
  # 2. Total number of vessels per fishing unit
  FU_tot <- active_vessels %>%
    group_by(across(all_of(group_vars))) %>%
    summarise(
      FU_tot = sum(fleet_engagement_number, na.rm = TRUE),
      .groups = "drop"
    )
  
  # 3. Number of vessels per fishing unit and landing site
  FU_repart <- active_vessels %>%
    group_by(across(all_of(c(group_vars, "landing_site")))) %>%
    summarise(
      FU_repart = sum(fleet_engagement_number, na.rm = TRUE),
      .groups = "drop"
    ) %>%
    left_join(
      FU_tot,
      by = group_vars
    ) %>%
    mutate(
      ratio = FU_repart / FU_tot
    )
  
  # 4. Repartition catch and effort by landing site
  report <- report %>%
    left_join(
      FU_repart,
      by = join_vars
    ) %>%
    mutate(
      catch_nominal_landed_site = catch_nominal_landed * ratio,
      effort_nominal_site = effort_nominal * ratio
    )
  
  return(report)
}

# ------------------------------------------------------------------------------------------------------------------------------------
# 5. Function of repartion by repart_var (with additional minor_strata en plus and reference period)
# ------------------------------------------------------------------------------------------------------------------------------------


repartition_catch_effort <- function(active_vessels, report,
                                     minor_strata = NULL,
                                     repart_var = "landing_site") {
  
  # 1. Grouping variables
  srata <- c("year", "month", minor_strata, "fishing_unit")
  srata <- group_vars[!is.na(group_vars)]
  
  # 2. Check the number of year/month combinations
  nb_periods <- active_vessels %>%
    distinct(year, month) %>%
    nrow()
  
  # If only one period is available, remove year and month
  # from the join variables
  if (nb_periods == 1) {
    join_vars <- setdiff(group_vars, c("year", "month"))
  } else {
    join_vars <- group_vars
  }
  
  # 3. Total number of vessels per fishing unit
  FU_tot <- active_vessels %>%
    group_by(across(all_of(strata))) %>%
    summarise(
      FU_tot = sum(fleet_engagement_number, na.rm = TRUE),
      .groups = "drop"
    )
  
  # 4. Number of vessels per fishing unit and repartition variable
  FU_repart <- active_vessels %>%
    group_by(across(all_of(c(strata, repart_var)))) %>%
    summarise(
      FU_repart = sum(fleet_engagement_number, na.rm = TRUE),
      .groups = "drop"
    ) %>%
    left_join(
      FU_tot,
      by = group_vars
    ) %>%
    mutate(
      ratio = FU_repart / FU_tot
    )
  
  # 5. Repartition catch and effort
  report <- report %>%
    left_join(
      FU_repart,
      by = join_vars
    ) %>%
    mutate(
      catch_nominal_landed_site = catch_nominal_landed * ratio,
      effort_nominal_site = effort_nominal * ratio
    )
  
  return(report)
}

# ------------------------------------------------------------------------------------------------------------------------------------
# 6. Function of repartion by repart_var (better period and active vessel functions)
# ------------------------------------------------------------------------------------------------------------------------------------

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

# ------------------------------------------------------------------------------------------------------------------------------------
# 6. Test function
# ------------------------------------------------------------------------------------------------------------------------------------

report<-read_xlsx("/Users/johannaherfaut/Fish Consult/FAO/Bahrain/BHR-ARTFISH/2026/BHR_2026_artfish_results-3.xlsx", sheet = "report")
active_vessels<-read_xlsx("/Users/johannaherfaut/Fish Consult/FAO/Bahrain/BHR-ARTFISH/2026/BHR_2026_artfish_results-3.xlsx", sheet = "active_vessels")

report<-subset(report, report$month %in% c(1,2))
active_vessels<-subset(active_vessels, active_vessels$month %in% c(1,2))

test<-repartition_catch_effort(active_vessels = active_vessels, report = report, minor_strata = "minor_strata", repart_var = "landing_site", active_vessels_strategy = "closest")
View(test)
