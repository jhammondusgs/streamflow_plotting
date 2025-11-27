# Code to get historical streamflow ranges separated by percentile classes and then plot any month or years streamflow as a duration hydrograph for the reference period 1991-2020
# site lists
library(data.table)
library(stringr)
library(dplyr)
setwd("/Users/johnhammond/Desktop/HCDN_state_duration")
oconus <- fread("/Users/johnhammond/Desktop/basinchar_and_report_sept_2011/spreadsheets-in-csv-format/AKHIPR_basinid.txt")
oconus$STAID <- as.numeric(oconus$STAID)
conus <- fread("/Users/johnhammond/Desktop/basinchar_and_report_sept_2011/spreadsheets-in-csv-format/conterm_basinid.txt")
conus$STAID <- as.numeric(conus$STAID)
oconus_HCDN <- subset(oconus, oconus$`HCDN-2009` == "yes")
conus_HCDN <- subset(conus, conus$`HCDN-2009` == "yes")
HCDN <- plyr::rbind.fill(conus_HCDN, oconus_HCDN)
# get streamflow statistics from NWIS, build a large table to save for later use
all_stats <- NA_real_
for(i in 737:743){
  # i = 121
  # failed 121, 250, 736
  stats_current <- readNWISstat(
    siteNumbers = str_pad(HCDN$STAID[i],8, "left","0"),
    parameterCd = "00060",
    startDate = "1991",
    endDate = "2020",
    convertType = TRUE,
    statReportType = "daily",
    statType = "ALL")
  stats_current <- stats_current[,c("site_no","count_nu" ,   
                                       "max_va"   ,       "min_va"   ,    "mean_va"    , 
                                    "p05_va"  ,     "p10_va"   ,    "p20_va"   ,    "p25_va"   ,    "p50_va"    ,  
                                    "p75_va"   ,    "p80_va"   ,    "p90_va"   ,    "p95_va")]
  # convert streamflow in cfs to mm/d
  current_info <- subset(HCDN, HCDN$STAID == HCDN$STAID[i])
  currentarea <- current_info$DRAIN_SQKM
  # get drainage area and then use this line
  #current$mmd <- 1000*(current$X_00060_00003*0.028316847*86400)/(currentarea*1000000)
  cols_to_convert <- c("max_va", "min_va",
    "mean_va", "p05_va", "p10_va", "p20_va", "p25_va",
    "p50_va", "p75_va", "p80_va", "p90_va", "p95_va")
  stats_current <- stats_current %>%
    mutate(across(all_of(cols_to_convert),
                  ~ 1000 * (.x * 0.028316847 * 86400) / (currentarea * 1e6)))
  all_stats <- rbind(all_stats, stats_current)
}

all_stats <- all_stats[-1,]

write.csv(all_stats, "all_daily_streamflow_statistics_HCDN_1991_2020.csv")
write.csv(HCDN, "HCDN_site_info_simple.csv")

# only keep sites with > 25 years out of the 30?


# download this water years streamflow for all sites


# convert to mmd from cfs

# median percentile and current year flow by state


# plot duration hydrograph for WY 2025 using geofacet




