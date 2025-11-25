library(ggplot2)
library(dataRetrieval)
library(lubridate)
# i = 1
site <- "01583500" # Little patuxent above wilde lake
# pull daily flow from NWIS
flow <- readNWISdv(siteNumbers = site,
                   parameterCd = "00060",
                   startDate =  "2024-10-01",
                   endDate = "2025-10-01")
flow$yday <- yday(flow$Date)
# pull daily flow statistics from NWIS
stats <- readNWISstat(
  siteNumbers = site,
  parameterCd = "00060",
  startDate = "1980",
  endDate = "2024",
  convertType = TRUE,
  statReportType = "daily",
  statType = "ALL")
# adding in day of calendar year
stats$DOY <- 1:366
# adding in month and day from a leap year
stats$datelong <- seq.Date(as.Date("2012-01-01"), as.Date("2012-12-31"), by = "days")
# plot percentile-based bands
ggplot(stats, aes(x = DOY)) +
  geom_ribbon(aes(ymin = min_va, ymax = p05_va), fill = "red", alpha = 0.5) +
  geom_ribbon(aes(ymin = p05_va, ymax = p10_va), fill = "orange", alpha = 0.5) +
  geom_ribbon(aes(ymin = p10_va, ymax = p25_va), fill = "gold", alpha = 0.4) +
  geom_ribbon(aes(ymin = p25_va, ymax = p75_va), fill = "white", alpha = 0.3) +
  geom_ribbon(aes(ymin = p75_va, ymax = p90_va), fill = "lightblue", alpha = 0.4) +
  geom_ribbon(aes(ymin = p90_va, ymax = p95_va), fill = "blue", alpha = 0.5) +
  geom_ribbon(aes(ymin = p95_va, ymax = max_va), fill = "blue", alpha = 0.5) +
  # streamflow line
  geom_line(data = flow, aes(x = yday, y = X_00060_00003), color = "black", size = 1) +
  #scale_y_sqrt()+ # alternate transformation for y axis
  scale_y_log10()+
  labs(
    title = "Duration Hydrograph with Percentile Bands",
    x = "Day of Year",
    y = "Flow (cfs)"
  ) +
  theme_minimal()

