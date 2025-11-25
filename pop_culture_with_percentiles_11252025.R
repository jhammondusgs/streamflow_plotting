#original author: Elmera Azadpour, modified by John Hammond
library(tidyverse) # includes ggplot etc
library(dataRetrieval) # pull gage data
library(ggridges) # make ridge plots
library(grid) # plot layout
library(cowplot) # for laying out the final plot
library(sysfonts) # for text editing
library(showtext) # for adding in google fonts
library(magick) # for adding logo
library(data.table)
# select gage of interest
site <- "01583500"
# --------------------------------------------
# Helper: Compute percentile of x within vector v
# --------------------------------------------
percentile_rank <- function(x, v) {
  ecdf(v)(x) * 100}
# --------------------------------------------
# 1. Pull reference-period flows (1991–2020)
# --------------------------------------------
ref_start <- "1991-01-01"
ref_end   <- "2020-12-31"
ref <- readNWISdv(siteNumbers = site,
                  parameterCd = "00060",
                  startDate =  ref_start,
                  endDate =    ref_end) %>%
  rename(date = Date, flow = X_00060_00003) %>%
  mutate(doy = yday(date))
# --------------------------------------------
# 2. Pull your analysis-period flows
# --------------------------------------------
analysis <- readNWISdv(siteNumbers = site,
                       parameterCd = "00060",
                       startDate = "2015-01-01",
                       endDate   = "2025-10-01") %>%
  rename(date = Date, flow = X_00060_00003) %>%
  mutate(doy = yday(date))
# --------------------------------------------
# 3. Function to get 30-day rolling DOY window
#    (handles wrapping around DOY=1 and DOY=365)
# --------------------------------------------
window_days <- function(target_doy, window = 30) {
  lower <- target_doy - floor(window/2)
  upper <- target_doy + floor(window/2)
  # wrap around year boundaries
  if (lower < 1) {
    return(c(lower + 365, 1:upper))
  } else if (upper > 365) {
    return(c(lower:365, 1:(upper - 365)))
  } else {
    return(lower:upper)}}
# --------------------------------------------
# 4. Compute percentile for each analysis date
# --------------------------------------------
analysis$percentile <- NA_real_
for (i in seq_len(nrow(analysis))) {
  target_doy <- analysis$doy[i]
  # rolling 30-day window around this DOY
  wdays <- window_days(target_doy, window = 30)
  # reference subset
  ref_sub <- ref %>% filter(doy %in% wdays)
  # compute percentile
  analysis$percentile[i] <- percentile_rank(analysis$flow[i], ref_sub$flow)
  analysis$year <- year(analysis$date)}
# plot settings
font_legend <- 'Questrial'
font_add_google(font_legend)
showtext_opts(dpi = 300, regular.wt = 300, bold.wt = 800)
showtext_auto(enable = TRUE)
# plot
ggplot(analysis, aes(x = doy, y = -year, group = year, height = flow, fill = percentile)) +
  geom_density_ridges_gradient(stat = "identity", scale = 10,
                               alpha = 0, color = "black") + xlim(1,365)+
  #scale_fill_viridis_c(option = "cividis", direction = -1)+
  scale_fill_viridis_c(option = "turbo", direction = -1)+
  coord_cartesian(clip="off") +
  #geom_text(x = 183, y = 2005, label = "", color = "blue", size = 10, hjust = 0.5, family = font_legend) +
  theme(panel.grid.major = element_blank(),
        panel.grid.minor = element_blank(),
        panel.background = element_rect(fill = "white"),
       # axis.line = element_blank(),
        axis.text.x = element_blank(),
        #plot.background = element_rect(fill = "white", color = NA), #set color to NA to avoid white border on plot
        axis.ticks.x = element_blank(),
       axis.title.y = element_blank(),
       axis.title.x = element_blank(),
       axis.text.y = element_blank(),
       legend.position="none",
        axis.ticks.y = element_blank()#,
       # text = element_text(size=26,family = font_legend, color = "white"),
  )
    