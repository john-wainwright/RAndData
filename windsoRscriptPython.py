# -*- coding: utf-8 -*-
"""
Created on Tue Dec  8 09:02:32 2026

@author: John Wainwright

This script has the original R version in the commented lines, followed by the 
  Python translation.

"""

#if (!require (tidyverse)){
#  install.packages ("tidyverse")
#  library (tidyverse)
#}

#if (!require (gridExtra)){
#  install.packages ("gridExtra")
#  library (gridExtra)
#}

#if (!require (grid)){
#  install.packages ("grid")
#  library (grid)
#}

#most of the tidyverse equivalents are in pandas
import pandas as pd
#
import matplotlib.pyplot as plt
#plotting from data frames is in seaborn
import seaborn as sns
#needed to carry out linear regression
from statsmodels.formula.api import ols
#needed for Analysis of Variance (ANOVA) on linear models
from statsmodels.stats.anova import anova_lm
from statsmodels.stats.multicomp import pairwise_tukeyhsd
import numpy as np

#durhamData <- read.csv ("https://raw.githubusercontent.com/john-wainwright/RAndData/refs/heads/main/DurhamWeather1850_2026.csv",
#                        header = TRUE)
durhamData = pd.read_csv ("https://raw.githubusercontent.com/john-wainwright/RAndData/refs/heads/main/DurhamWeather1850_2026.csv")

#head (durhamData)

durhamData.head ()

#summary (durhamData)
durhamData.describe ()

#mean (durhamData$Tmax, na.rm = TRUE)
#median (durhamData$Tmax, na.rm = TRUE)
#sd (durhamData$Tmax, na.rm = TRUE)

print (durhamData ["Tmax"].mean ())
print (durhamData ["Tmax"].median ())
print (durhamData ["Tmax"].std ())

#Add your own calculations here for the Tmin and rainfall data series:
    
#durhamData <- durhamData %>%
#  mutate (date = make_date (year, month, day))

durhamData ["date"] = pd.to_datetime ({"year": durhamData ["year"], "month": durhamData ["month"], "day": durhamData ["day"]})

#ggplot (data = durhamData) +
#  geom_line (aes (x = date, y = Tmax))

sns.lineplot (data = durhamData, x = "date", y = "Tmax")

#ggplot (data = durhamData) +
#  geom_line (aes (x = date, y = Tmin))
#ggplot (data = durhamData) +
#  geom_line (aes (x = date, y = rainfall))

sns.lineplot (data = durhamData, x = "date", y = "Tmin")

sns.lineplot (data = durhamData, x = "date", y = "rainfall")

#durhamAnnual <- durhamData %>%
#  group_by (year) %>%
#  summarize (Tmax = mean (Tmax, na.rm = TRUE),
#             Tmin = mean (Tmin, na.rm = TRUE),
#             rainfall = sum (rainfall, na.rm = TRUE))

durhamAnnual = durhamData [["year", "Tmax", "Tmin"]].groupby (["year"]).mean ()

durhamAnnual ["rainfall"] = durhamData [["year", "rainfall"]].groupby (["year"]).sum ()    

#ggplot (data = durhamAnnual) +
#  geom_line (aes (x = year, y = Tmax, colour = "Tmax")) +
#  geom_line (aes (x = year, y = Tmin, colour = "Tmin")) +
#  labs (x = "year", y = "temperature [°C]", colour = "variable")

#ggplot (data = durhamAnnual) +
#  geom_line (aes (x = year, y = rainfall)) +
#  labs (x = "year", y = "rainfall [mm]")

fig, axs = plt.subplots ()
tsPlot = sns.lineplot (data = durhamAnnual,
                       x = "year", y = "Tmax",
                       label = "Tmax", ax = axs)
tsPlot = sns.lineplot (data = durhamAnnual,
                       x = "year", y = "Tmin",
                       label = "Tmin", ax = axs)
tsPlot.set (xlabel = "year", ylabel = "temperature  [°C]")
plt.show ()

fig1, axs1 = plt.subplots ()
tsPlot1 = sns.lineplot (data = durhamAnnual,
                        x = "year", y = "rainfall",
                        ax = axs1)
tsPlot.set (xlabel = "year", ylabel = "rainfall  [mm]")
plt.show ()

#tail (durhamData)

durhamData.tail ()

#durhamAnnual <- durhamData %>%
#  filter (year < 2026) %>%
#  group_by (year) %>%
#  summarize (Tmax = mean (Tmax, na.rm = TRUE),
#             Tmin = mean (Tmin, na.rm = TRUE),
#             rainfall = sum (rainfall, na.rm = TRUE))

durhamAnnual = durhamData [durhamData ["year"] < 2026] [["year", "Tmax", "Tmin"]].groupby (["year"]).mean ()
durhamAnnual ["rainfall"] = durhamData [durhamData ["year"] < 2026] [["year", "rainfall"]].groupby (["year"]).sum ()

#ggplot (data = durhamAnnual) +
#  geom_line (aes (x = year, y = Tmax, colour = "Tmax")) +
#  geom_line (aes (x = year, y = Tmin, colour = "Tmin")) +
#  labs (x = "year", y = "temperature [°C]", colour = "variable")

#ggplot (data = durhamAnnual) +
#  geom_line (aes (x = year, y = rainfall)) +
#  labs (x = "year", y = "rainfall [mm]")

fig, axs = plt.subplots ()
tsPlot = sns.lineplot (data = durhamAnnual,
                       x = "year", y = "Tmax",
                       label = "Tmax", ax = axs)
tsPlot = sns.lineplot (data = durhamAnnual,
                       x = "year", y = "Tmin",
                       label = "Tmin", ax = axs)
tsPlot.set (xlabel = "year", ylabel = "temperature  [°C]")
plt.show ()

fig1, axs1 = plt.subplots ()
tsPlot1 = sns.lineplot (data = durhamAnnual,
                        x = "year", y = "rainfall",
                        ax = axs1)
tsPlot.set (xlabel = "year", ylabel = "rainfall  [mm]")
plt.show ()

#durhamAnnual <- durhamAnnual %>%
#  rowwise () %>%
#  mutate (Tmean = (Tmin + Tmax) / 2.) %>%
#  ungroup ()

#ggplot (data = durhamAnnual) +
#  geom_line (aes (x = year, y = Tmax, colour = "Tmax")) +
#  geom_line (aes (x = year, y = Tmean, colour = "Tmean")) +
#  geom_line (aes (x = year, y = Tmin, colour = "Tmin")) +
#  labs (x = "year", y = "temperature [°C]", colour = "variable")

durhamAnnual ["Tmean"] = (durhamAnnual ["Tmin"] + durhamAnnual ["Tmax"]) / 2.

fig, axs = plt.subplots ()
tsPlot = sns.lineplot (data = durhamAnnual,
                       x = "year", y = "Tmax",
                       label = "Tmax", ax = axs)
tsPlot = sns.lineplot (data = durhamAnnual,
                       x = "year", y = "Tmean",
                       label = "Tmean", ax = axs)
tsPlot = sns.lineplot (data = durhamAnnual,
                       x = "year", y = "Tmin",
                       label = "Tmin", ax = axs)
tsPlot.set (xlabel = "year", ylabel = "temperature  [°C]")
plt.show ()

#CET <- read.table ("https://raw.githubusercontent.com/john-wainwright/RAndData/refs/heads/main/meantemp_seasonal_totals.txt",
#                   sep = "",
#                   header = TRUE,
#                   skip = 9,
#                   na.strings = c ("NA", "-99.9"))
#
#EWP <- read.table ("https://raw.githubusercontent.com/john-wainwright/RAndData/refs/heads/main/HadEWP_monthly_totals.txt",
#                   sep = "",
#                   header = TRUE,
#                   skip = 5,
#                   na.strings = c ("NA", "-99.9"))

CET = pd.read_csv ("https://raw.githubusercontent.com/john-wainwright/RAndData/refs/heads/main/meantemp_seasonal_totals.txt", 
                   sep = "\s+", skiprows = 9, na_values = ["NA", "-99.9"])

EWP = pd.read_csv ("https://raw.githubusercontent.com/john-wainwright/RAndData/refs/heads/main/HadEWP_monthly_totals.txt", 
                   sep = "\s+", skiprows = 5, na_values = ["NA", "-99.9"])


#combinedData <- CET %>%
#  left_join (EWP, by = c ("Year")) %>%
#  filter (Year < 2026) %>%
#  mutate (temperature = Annual.x,
#          precipitation = Annual.y) %>%
#  select (c (Year, temperature, precipitation)) %>%
#  left_join (durhamAnnual,
#              by = c ("Year" = "year"))
  
combinedData = CET.merge (EWP, 
                          on = "Year", 
                          how = "left").rename (columns = {"Annual_x": 
                                                           "temperature", 
                                                           "Annual_y": 
                                                           "precipitation"}).merge (durhamAnnual, 
                                                                                    left_on = "Year",
                                                                                    right_on = "year",
                                                                                    how = "left")
combinedData = combinedData [combinedData ["Year"] < 2026]
combinedData = combinedData [["Year", "temperature", "precipitation", "Tmean", "rainfall"]]

#panel1 <- ggplot (data = combinedData) +
#  geom_line (aes (x = Year, y = temperature, colour = "CET")) +
#  geom_line (aes (x = Year, y = Tmean, colour = "Durham")) +
#  labs (y = "temperature [°C]", colour = "variable") +
#  theme (axis.title.x = element_blank (),
#         axis.text.x = element_blank ())

#panel2 <- ggplot (data = combinedData) +
#  geom_line (aes (x = Year, y = precipitation, colour = "EWP")) +
#  geom_line (aes (x = Year, y = rainfall, colour = "Durham")) +
#  labs (x = "year", y = "precipitation [mm]", colour = "variable")

#panel1Grob <- ggplotGrob (panel1)
#panel2Grob <- ggplotGrob (panel2)

#grobCombined <- arrangeGrob (rbind (panel1Grob, panel2Grob,
#                                    size = "max"),
#                             ncol = 1)
#grid.newpage ()
#grid.draw (grobCombined)

fig, axs = plt.subplots (ncols = 1, nrows = 2, sharex = True, layout = "constrained")
panel1 = sns.lineplot (data = combinedData,
                       x = "Year", y = "temperature",
                       label = "CET", ax = axs [0])
panel1 = sns.lineplot (data = combinedData,
                       x = "Year", y = "Tmean",
                       label = "Durham", ax = axs [0])
axs [0].xaxis.set_label_text ("")
panel1.set (ylabel = "temperature  [°C]")

panel2 = sns.lineplot (data = combinedData,
                       x = "Year", y = "precipitation",
                       label = "EWP", ax = axs [1])
panel2 = sns.lineplot (data = combinedData,
                       x = "Year", y = "rainfall",
                       label = "Durham", ax = axs [1])
panel2.set (xlabel = "year", ylabel = "precipitation  [mm]")

plt.show ()

#panel1a <- ggplot (data = combinedData) +
#  geom_point (aes (x = temperature, y = Tmean)) +
#  geom_abline () +
#  geom_smooth (aes (x = temperature, y = Tmean),
#               method = "lm", formula = y ~ 0 + x) +
#  annotate (geom = "text", x = 10.5, y = 10.2,
#            label = "1:1",
#            colour = "black",
#            size = 4) +
#  labs (x = "CET temperature [°C]",
#        y = "Durham temperature [°C]")

#panel2a <- ggplot (data = combinedData) +
#  geom_point (aes (x = precipitation, y = rainfall)) +
#  geom_abline () +
#  geom_smooth (aes (x = precipitation, y = rainfall),
#               method = "lm", formula = y ~ 0 + x) +
#  annotate (geom = "text", x = 1040, y = 990,
#            label = "1:1",
#            colour = "black",
#            size = 4) +
#  labs (x = "EWP precipitation [mm]",
#        y = "Durham precipitation [mm]")

#panel1aGrob <- ggplotGrob (panel1a)
#panel2aGrob <- ggplotGrob (panel2a)

#grobCombined_a <- arrangeGrob (cbind (panel1aGrob, panel2aGrob,
#                                    size = "max"))
#grid.newpage ()
#grid.draw (grobCombined_a)

fig, axs = plt.subplots (ncols = 2, nrows = 1, layout = "constrained")

panel1a = sns.scatterplot (data = combinedData,
                           x = "temperature", y = "Tmean",
                           ax = axs [0])
axs [0].axline (xy1 = (7, 7), slope = 1, color = "black")
axs [0].annotate ("1:1", xy = (10.65, 10.5))  
panel1a.set (xlabel = "CET temperature  [°C]",
             ylabel = "Durham temperature  [°C]")

panel2a = sns.scatterplot (data = combinedData,
                           x = "precipitation", y = "rainfall",
                           ax = axs [1])
panel2a = sns.regplot (data = combinedData,
                       x = "precipitation", y = "rainfall",
                       ax = axs [1], line_kws = dict (color = "black"))
axs [1].annotate ("1:1", xy = (1040, 104))  
panel2a.set (xlabel = "EWP precipitation  [mm]",
             ylabel = "Durham precipitation  [mm]")

plt.show ()

#temperatureModel1 <- lm (data = combinedData,
#                         Tmean ~ temperature)
#summary (temperatureModel1)

temperatureModel1 = ols ("Tmean ~ temperature", data = combinedData).fit ()
print (temperatureModel1.summary ())

anova_results_temperatureModel1 = anova_lm (temperatureModel1)

print ('\nANOVA results')
print (anova_results_temperatureModel1)

#precipitationModel1 <- lm (data = combinedData,
#                           rainfall ~ precipitation)
#summary (precipitationModel1)

precipitationModel1 = ols ("rainfall ~ precipitation", data = combinedData).fit ()
print (precipitationModel1.summary ())

anova_results_precipitationModel1 = anova_lm (precipitationModel1)

print ('\nANOVA results')
print (anova_results_precipitationModel1)

#temperature_CE <- data.frame (temperature = combinedData$temperature)
#predTemperatureDurham <- predict (temperatureModel1,
#                                  temperature_CE,
#                                  se.fit = TRUE)

#precipitation_EW <- data.frame (precipitation =
#                                combinedData$precipitation)
#predPrecipitationDurham <- predict (precipitationModel1,
#                                    precipitation_EW,
#                                    se.fit = TRUE)

#proxiesDurham <- data.frame (Year = combinedData$Year)
#proxiesDurham <- cbind (proxiesDurham,
#                        temperature = predTemperatureDurham$fit,
#                        temperature_lwr = predTemperatureDurham$fit -
#                          2. * predTemperatureDurham$se.fit,
#                        temperature_hgr = predTemperatureDurham$fit +
#                          2. * predTemperatureDurham$se.fit,
#                        precipitation = predPrecipitationDurham$fit,
#                        precipitation_lwr = predPrecipitationDurham$fit -
#                          2. * predPrecipitationDurham$se.fit,
#                        precipitation_hgr = predPrecipitationDurham$fit +
#                          2. * predPrecipitationDurham$se.fit)

#durham_panel1 <- ggplot (data = proxiesDurham) +
#  geom_line (aes (x = Year, y = temperature),
#             colour = "red", alpha = 0.5) +
#  geom_ribbon (aes (x = Year,
#                    ymin = temperature_lwr,
#                    ymax = temperature_hgr),
#               fill = "red", alpha = 0.5) +
#  geom_point (data = durhamAnnual,
#              aes (x = year, y = Tmean),
#              size = 1, colour = "darkgrey") +
#  labs (x = "year",
#        y = "predicted temperature [°C]")

#durham_panel2 <- ggplot (data = proxiesDurham) +
#  geom_line (aes (x = Year, y = precipitation),
#             colour = "blue", alpha = 0.5) +
#  geom_ribbon (aes (x = Year,
#                    ymin = precipitation_lwr,
#                    ymax = precipitation_hgr),
#               fill = "blue", alpha = 0.5) +
#  geom_point (data = durhamAnnual,
#              aes (x = year, y = rainfall),
#              size = 1, colour = "darkgrey") +
#  labs (y = "predicted precipitation [mm]") +
#  theme (axis.title.x = element_blank (),
#         axis.text.x = element_blank ())

#durham_g1 <- ggplotGrob (durham_panel1)
#durham_g2 <- ggplotGrob (durham_panel2)

#grobCombinedDurham <- arrangeGrob (rbind (durham_g2, durham_g1,
#                                          size = "max"),
#                                   ncol = 1)
#grid.newpage ()
#grid.draw (grobCombinedDurham)

temperature_CE = pd.DataFrame ({"temperature": combinedData ["temperature"]})
predTemperatureDurham = temperatureModel1.predict (temperature_CE)

precipitation_EW = pd.DataFrame ({"precipitation": combinedData ["precipitation"]})
predPrecipitationDurham = precipitationModel1.predict (precipitation_EW)

proxiesDurhamTemp = pd.DataFrame ({"Year": combinedData ["Year"]})
proxiesDurhamTemp = pd.concat ([proxiesDurhamTemp, temperatureModel1.get_prediction().summary_frame()], 
                               axis = 1)      

proxiesDurhamPptn = pd.DataFrame ({"Year": combinedData ["Year"]})
proxiesDurhamPptn = pd.concat ([proxiesDurhamPptn, precipitationModel1.get_prediction().summary_frame()],
                               axis = 1)    
  
fig, axs = plt.subplots (ncols = 1, nrows = 2, sharex = True, layout = "constrained")
durham_panel1 = sns.lineplot (data = proxiesDurhamTemp,  
                              x = "Year", y = "mean",
                              label = "CET", color = "red", alpha = 0.5,
                              ax = axs [1])
axs [1].fill_between (proxiesDurhamTemp ["Year"], 
                      proxiesDurhamTemp ["mean_ci_lower"], 
                      proxiesDurhamTemp ["mean_ci_upper"],
                      facecolor = 'blue', alpha = 0.5)
durham_panel1 = sns.scatterplot (data = durhamAnnual,
                                 x = "year", y = "Tmean",
                                 label = "Durham", color = "darkgrey",
                                 ax = axs [1])

durham_panel2 = sns.lineplot (data = proxiesDurhamPptn,  
                              x = "Year", y = "mean",
                              label = "EWP", color = "blue", alpha = 0.5,
                              ax = axs [0])
axs [0].fill_between (proxiesDurhamPptn ["Year"], 
                      proxiesDurhamPptn ["mean_ci_lower"], 
                      proxiesDurhamPptn ["mean_ci_upper"],
                      facecolor = 'blue', alpha = 0.5)
durham_panel2 = sns.scatterplot (data = durhamAnnual,
                              x = "year", y = "rainfall",
                              label = "Durham", color = "darkgrey",
                              ax = axs [0])

plt.savefig ("DurhamClimateComparisons.png")

plt.savefig ("DurhamClimateComparisons.jpg",
             format = "jpg",
             dpi = 600)

plt.show ()

#ggsave (file = "DurhamClimateComparisons.png",
#        grobCombinedDurham)

#Note the equivalent code is moved above before the plt.show () statement
#plt.savefig ("DurhamClimateComparisons.png")

#ggsave ("DurhamClimateComparisons.jpg",
#        plot = grobCombinedDurham,
#        device = "jpg",
#        width = 240,
#        height = 240,
#        units = "mm",
#        dpi = 600)

#Note the equivalent code is moved above before the plt.show () statement
#plt.savefig ("DurhamClimateComparisons.jpg",
#             format = "jpg",
#             dpi = 600)

#dateRanges <- c ("1850-1879", "1880-1909", "1910-1939",
#                 "1939-1969", "1970-1999", "2000-2025")
#durham30YearBlocks <- durhamAnnual %>%
#  mutate (thirty_year = as.factor (dateRanges [trunc ((year - 1850) /
#                                                        30, 0) + 1]))

#ggplot  (data = durham30YearBlocks) +
#  geom_histogram (aes (x = rainfall)) +
#  facet_grid (~thirty_year) +
#  labs (x = "rainfall  [mm]")

dateRanges = ["1850-1879", "1880-1909", "1910-1939",
              "1939-1969", "1970-1999", "2000-2025"]
durham30YearBlocks = durhamAnnual.reset_index () [["year", "rainfall", "Tmean"]]
durham30YearBlocks ["thirty_year"] = pd.cut (durham30YearBlocks ["year"], bins = np.arange (1849, 2030, 30), labels = dateRanges)

facetPlot = sns.FacetGrid (durham30YearBlocks, col = "thirty_year")
facetPlot = facetPlot.map (sns.histplot, "rainfall")
facetPlot.set_xlabels ("rainfall  [mm]")
plt.show ()

#std.err <- function (x){
#  output <- sd (x, na.rm = TRUE) / sqrt (sum (!is.na (x)))
#  return (output)
#}

#durhamRainStats1961_1990 <- durhamAnnual %>%
#  filter (year >= 1961 & year <= 1990) %>%
#  summarize (mean = mean (rainfall, na.rm = TRUE),
#             se = std.err (rainfall),
#             sd = sd (rainfall, na.rm = TRUE))
#durhamTempStats1961_1990 <- durhamAnnual %>%
#  filter (year >= 1961 & year <= 1990) %>%
#  summarize (mean = mean (Tmean, na.rm = TRUE),
#             se = std.err (Tmean),
#             sd = sd (Tmean, na.rm = TRUE))

#ggplot  (data = durham30YearBlocks) +
#  geom_boxplot (aes (x = thirty_year, y = rainfall)) +
#  geom_abline (intercept = durhamRainStats1961_1990$mean,
#               slope = 0, linetype = "dashed", colour = "blue") +
#  geom_abline (intercept = durhamRainStats1961_1990$mean +
#                 2 * durhamRainStats1961_1990$se,
#               slope = 0, linetype = "dotted", colour = "blue") +
#  geom_abline (intercept = durhamRainStats1961_1990$mean -
#                 2 * durhamRainStats1961_1990$se,
#               slope = 0, linetype = "dotted", colour = "blue") +
#  labs (x = "30-year periods", y = "rainfall  [mm]")

durhamAnnual = durhamAnnual.reset_index ()
durhamRainStats1961_1990Mean = durhamAnnual [durhamAnnual ["year"] >= 1961] [durhamAnnual ["year"] <= 1990] ["rainfall"].mean ()
durhamRainStats1961_1990SE = durhamAnnual [durhamAnnual ["year"] >= 1961] [durhamAnnual ["year"] <= 1990] ["rainfall"].sem ()
durhamRainStats1961_1990SD = durhamAnnual [durhamAnnual ["year"] >= 1961] [durhamAnnual ["year"] <= 1990] ["rainfall"].std ()

durhamTempStats1961_1990Mean = durhamAnnual [durhamAnnual ["year"] >= 1961] [durhamAnnual ["year"] <= 1990] ["Tmean"].mean ()
durhamTempStats1961_1990SE = durhamAnnual [durhamAnnual ["year"] >= 1961] [durhamAnnual ["year"] <= 1990] ["Tmean"].sem ()
durhamTempStats1961_1990SD = durhamAnnual [durhamAnnual ["year"] >= 1961] [durhamAnnual ["year"] <= 1990] ["Tmean"].std ()

fig, axs = plt.subplots ()
boxplot1 = sns.boxplot (data = durham30YearBlocks,
                        x = "thirty_year", y = "rainfall")
axs.axline (xy1 = (0, durhamRainStats1961_1990Mean), 
                slope = 0, linestyle = "dashed", color = "blue")
axs.axline (xy1 = (0, durhamRainStats1961_1990Mean + 
                       2 * durhamRainStats1961_1990SE), 
                slope = 0, linestyle = "dotted", color = "blue")
axs.axline (xy1 = (0, durhamRainStats1961_1990Mean - 
                       2 * durhamRainStats1961_1990SE), 
                slope = 0, linestyle = "dotted", color = "blue")
boxplot1.set (xlabel = "30-year periods", ylabel = "rainfall  [mm]")

plt.show ()

#durhamRainAov <- aov (data = durham30YearBlocks,
#                      rainfall ~ thirty_year)
#summary (durhamRainAov)
#TukeyHSD (durhamRainAov, ordered = TRUE)

durhamRainAov = ols ("rainfall ~ thirty_year", data = durham30YearBlocks).fit ()
print (durhamRainAov.summary ())

res = pairwise_tukeyhsd (durham30YearBlocks ["rainfall"], 
                         durham30YearBlocks ["thirty_year"])
print (res.summary ())

#ggplot  (data = durham30YearBlocks) +
#  geom_boxplot (aes (x = thirty_year, y = Tmean)) +
#  geom_abline (intercept = durhamTempStats1961_1990$mean,
#               slope = 0, linetype = "dashed", colour = "blue") +
#  geom_abline (intercept = durhamTempStats1961_1990$mean +
#                 2 * durhamTempStats1961_1990$se,
#               slope = 0, linetype = "dotted", colour = "blue") +
#  geom_abline (intercept = durhamTempStats1961_1990$mean -
#                 2 * durhamTempStats1961_1990$se,
#               slope = 0, linetype = "dotted", colour = "blue") +
#  labs (x = "30-year periods", y = "mean air temperature  [°C]")

fig, axs = plt.subplots ()
boxplot1 = sns.boxplot (data = durham30YearBlocks,
                        x = "thirty_year", y = "Tmean")
axs.axline (xy1 = (0, durhamTempStats1961_1990Mean), 
                slope = 0, linestyle = "dashed", color = "blue")
axs.axline (xy1 = (0, durhamTempStats1961_1990Mean + 
                       2 * durhamTempStats1961_1990SE), 
                slope = 0, linestyle = "dotted", color = "blue")
axs.axline (xy1 = (0, durhamTempStats1961_1990Mean - 
                       2 * durhamTempStats1961_1990SE), 
                slope = 0, linestyle = "dotted", color = "blue")
boxplot1.set (xlabel = "30-year periods", ylabel = "temperature  [°C]")

plt.show ()

#durhamTempAov <- aov (data = durham30YearBlocks,
#                      Tmean ~ thirty_year)
#summary (durhamTempAov)
#TukeyHSD (durhamTempAov, ordered = TRUE)

durhamTempAov = ols ("Tmean ~ thirty_year", data = durham30YearBlocks).fit ()
print (durhamTempAov.summary ())

res = pairwise_tukeyhsd (durham30YearBlocks ["Tmean"], 
                         durham30YearBlocks ["thirty_year"])
print (res.summary ())