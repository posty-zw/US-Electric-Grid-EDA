
# EIA U.S. Electric Grid Operating Data — EBA.txt
# Exploratory Data Analysis — 2025 Slice
# Dataset: EIA Form 930 (EBA.zip)
# Source: https://www.eia.gov/opendata/bulk/EBA.zip

#1. load libraries ----
# un-comment to install package if needed
# install.packages("jsonlite")
# install.packages("data.table")
# install.packages("dplyr")
# install.packages("lubridate")
# install.packages("ggplot2")
# install.packages("ggridges")
# install.packages("RColorBrewer")
# install.packages("scales")
# install.packages("knitr")
# install.packages("kableExtra")
# install.packages("psych")

library(jsonlite)      # JSON parsing
library(data.table)    # fast data wrangling, in-place := operator
library(dplyr)         # pipe operator for the formatTable() chain
library(lubridate)     # datetime parsing (ymd_h, year, month, wday)
library(ggplot2)       # primary visualization 
library(ggridges)      # ridge density plots 
library(RColorBrewer)  # color palettes
library(scales)        # axis formatting
library(knitr)         # table formatting
library(kableExtra)    # table styling
library(psych)         # descriptive statistics (describe, skew, kurtosis)

# uniform table formatting function
formatTable<- function(df, caption, digits= 3){
  knitr::kable(
    df,
    align= "c",
    format= "html",
    caption= caption,
    digits= digits
  ) %>%
    kableExtra::kable_classic_2(
      html_font= "calibri",
      position= "center",
      font_size= 13
    ) %>%
    kableExtra::kable_styling(
      bootstrap_options= c("condensed", "striped")
    )
}

#2. Load dataset----
allLines<- readLines(file.choose(), warn= FALSE)

## Inspect raw file structure before parsing ----
# Each line is a full JSON record — view one to confirm structure
length(allLines) # number of total series in the raw EBA file
nchar(allLines[1]) # how long is the first line
substr(allLines[1], 1, 500) # first 500 chars of line 1

# Parse one line to see the field structure
sample<- fromJSON(allLines[1], simplifyVector= TRUE)
str(sample)    # lists all fields in the record
head(sample$data, 5)   # first 5 rows of the [timestamp, value] matrix

## filter relevant series----
keepPatterns<- c("\\.D\\.H",  # demand hourly
                 "\\.NG\\.SUN\\.", # solar (no integrated storage)
                 "\\.NG\\.SNB\\.", # solar with integrated battery
                 "\\.NG\\.WND\\.", # wind (no integrated storage)
                 "\\.NG\\.WNB\\.", # wind with integrated battery
                 "\\.NG\\.COL\\.", # coal
                 "\\.NG\\.NG\\.",  # natural gas
                 "\\.NG\\.NUC\\.", # nuclear
                 "\\.NG\\.WAT\\.", # hydro (excluding pumped storage)
                 "\\.NG\\.BAT\\.", # battery storage (added Jan 2025)
                 "\\.NG\\.OIL\\.", # petroleum products
                 "\\.TI\\.H" # total interchange
)

# grep each pattern separately then combine----
relevantIndex<- unique(unlist(lapply(keepPatterns, grep, x= allLines,
                                     fixed= FALSE)))
relevantIndex<- sort(relevantIndex)  # preserve the original file order for the batch loop

## Count of series retained after pattern filter ----
nSeriesKept<- length(relevantIndex) 

## Diagnostic: what did the filter discard? ----
discardedIndex<- setdiff(seq_along(allLines), relevantIndex)
discardedSample<- regmatches(
  allLines[head(discardedIndex, 20)],
  regexpr('"series_id"\\s*:\\s*"[^"]+"', allLines[head(discardedIndex, 20)])
)
discardedSample

##2b. Parse JSON lines and unnest hourly records ----
parseSeries<- function(line){
  record<- fromJSON(line, simplifyVector= TRUE)
  matrix<- record$data
  if (is.null(matrix) || nrow(matrix) == 0) return(NULL)  # skip empty series
  data.table(
    seriesID = record$series_id,
    name = record$name,
    units = record$units,
    timestamp = matrix[, 1],
    valueRaw = matrix[, 2]
  )
}

# Batch processing
batchSize<- 300
nBatches<- ceiling(length(relevantIndex)/ batchSize)
resultList<- vector("list", nBatches)

# Loop through each batch of line indices, parse, and store the resulting
# data.table in the pre-allocated list
for (i in seq_len(nBatches)){
  index<- relevantIndex[((i -1)* batchSize + 1) : min(i * batchSize,
                                                      length(relevantIndex))]
  resultList[[i]]<- rbindlist(lapply(allLines[index], parseSeries), fill= TRUE)
}

df<- rbindlist(resultList, fill= TRUE)  # keep peak memory flat

## Drop local time duplicates and keep 2025 only -----
df<- df[grepl("\\.H$", seriesID)]  # drop local-time,keep UTC only
df[, datetime := ymd_h(timestamp, tz= "UTC")]   # parse the UTC timestamp string into POSIXct
df<- df[!is.na(datetime)]  # drop EIA. Malformed timestamps
df<- df[year(datetime) == 2025]  # 2025 slice

# Initial Inspection ----
## Structure and dimensions----
str(df)
dim(df)
head(df, 5)
tail(df, 5)

## Convert valueRaw to numeric and extract metadata----
df[, value := suppressWarnings(as.numeric(valueRaw))]

# seriesID format: EBA.<BA>-<PARTNER>.<TYPE>.<SOURCE>.H
df[, baCode   := sub("EBA[.]([^-]+)-.*", "\\1", seriesID)]

# Data type: demand (.D.H), interchange (.TI.H), or generation (everything else)
df[, dataType := fifelse(grepl("[.]D[.]H", seriesID), "Demand",
                         fifelse(grepl("[.]TI[.]H", seriesID), "Interchange",
                                 "Generation"))]

# Fuel type
df[, fuelType := fifelse(grepl("[.]SUN[.]|[.]SNB[.]", seriesID), "Solar",
                          fifelse(grepl("[.]WND[.]|[.]WNB[.]", seriesID), "Wind",
                                  fifelse(grepl("[.]COL[.]", seriesID), "Coal",
                                          fifelse(grepl("[.]NUC[.]",  seriesID), "Nuclear",
                                                  fifelse(grepl("[.]WAT[.]", seriesID), "Hydro",
                                                          fifelse(grepl("[.]NG[.]NG[.]",  seriesID), "NatGas",
                                                                  fifelse(grepl("[.]BAT[.]",  seriesID), "Battery",
                                                                          fifelse(grepl("[.]OIL[.]",  seriesID), "Oil",
                                                                                  "Other"))))))))]


## Compute temporal features ----
df[, `:=`(
  hour = hour(datetime), # 0-23
  dow = wday(datetime, label= TRUE, abb= TRUE), # Mon-Sun factor
  dowN = wday(datetime),  # 1-7 numeric
  monthN= month(datetime), # 1-12
  date = as.Date(datetime), # date without time
  season= fifelse(month(datetime) %in% c(12, 1, 2), "Winter",
                  fifelse(month(datetime) %in% c(3, 4, 5), "Spring",
                          fifelse(month(datetime) %in% c(6, 7, 8), "Summer",
                                  "Fall")))
)]

#4. Description statistics ----

## overall — all numeric variables at a glance
#df[, .(value, hour, dowN, monthN)] %>%
#  psych::describe() %>%
#  formatTable("Descriptive Statistics — Overall (Before Cleaning)")

## demand — the series we're building cost/procurement insights from
df[dataType == "Demand", .(value, hour, dowN, monthN)] %>%
  psych::describe() %>%
  formatTable(caption= "Descriptive Statistics — Demand (Before Cleaning)")

## generation by fuel — shows which fuels have garbage values or gaps
formatTable(
  df[dataType == "Generation", .(
    n = .N,
    meanMWh = round(mean(value, na.rm= T), 1),
    medianMWh= round(median(value, na.rm= T), 1),
    minMWh = min(value, na.rm= T),
    maxMWh = max(value, na.rm= T),
    NAs = sum(is.na(value))
  ), by= fuelType][order(-meanMWh)],
  caption= "Descriptive Statistics — by Fuel Type (Before Cleaning)"
)

#5. Data cleaning ----
#5a. Remove EIA error flags- extreme negative are sentine codes not measurements----
nGarbage<- nrow(df[value < -50000 | value > 10000000])
df[value < -50000 | value >10000000, value := NA]
garbagePct<- 100 * nGarbage / nrow(df)

##5b. Remove duplicates ----
df<- unique(df, by= c("seriesID", "datetime"))

#6. missingness diagnosis----
##6a. Overall missingness per column ----
colMissing<- data.table(
  column = names(df),
  nMiss = sapply(df, function(x) sum(is.na(x))),
  missPct= sapply(df, function(x) round(100 * mean(is.na(x)), 4))
)[order(-missPct)]

formatTable(colMissing, caption= "Missingness Rate by Column") 

##6b. Missingness rate by BA  ----
missByBa<- df[, .(missPct= round(100 * mean(is.na(value)), 4)), by= baCode
][order(-missPct)]

formatTable(head(missByBa, 10), caption= "Top 10 BAs by Missingness Rate")

##6c. Missingness rate by fuel type ----
missByFuel<- df[, .(
  nObs = .N,
  nMiss = sum(is.na(value)),
  missPct= round(100 * mean(is.na(value)), 4)
), by= fuelType][order(-missPct)]

formatTable(missByFuel, caption= "Missingness Rate by Fuel Type")

##6d. missingness by series type ----
missCombined <- rbind(
  df[dataType != "Generation",  # Demand + Interchange
     .(missPct = round(100 * mean(is.na(value)), 4)),
     by = .(label = dataType)],
  df[dataType == "Generation" & fuelType != "Other",  # each fuel separately
     .(missPct = round(100 * mean(is.na(value)), 4)),
     by = .(label = fuelType)]
)[order(-missPct)]

par(mar = c(5, 8, 4, 2))   # widen left margin for labels
barplot(missCombined$missPct,
        names.arg = missCombined$label,
        horiz = TRUE,
        las = 1,
        col = "#065A82",
        xlim = c(0, max(missCombined$missPct) * 1.1),
        xlab = "Missing (%)",
        main = "Missingness Rate by Series Type — 2025")
par(mar = c(5, 4, 4, 2))   # reset margins

##6e. Drop Interchange — not used in any downstream analysis ----
df <- df[dataType != "Interchange"]

## Confirm zero NAs remain----
sum(is.na(df))


## Before vs After cleaning — density comparison ----
#valueAfter<- data.table(value= df$value, stage= "After Cleaning")
#valueBoth<- rbind(valueBefore, valueAfter)

#ggplot(valueBoth, aes(x= value / 1e3, fill= stage)) +
#  geom_density(alpha= 0.5) +
#  scale_fill_manual(values= c("Before Cleaning"= "#EF4444", "After Cleaning"= "#3B82F6")) +
#  labs(title= "Value Distribution: Before vs After Cleaning",
#       x= "Value (Thousand MWh)", y= "Density", fill= NULL,
#       caption= "Source: EIA Form 930") +
#  themeEia

#7. Outlier detection (4*IQR per series)
# stricter than 1.5xIQR because extreme grid events (heatwaves, polar vortex)
# are genuine signals — flag but do NOT remove
df[, `:=`(
  q25= quantile(value, 0.25, na.rm= TRUE),
  q75= quantile(value, 0.75, na.rm= TRUE)
), by= seriesID]
df[, iqrVal   := q75 - q25]
df[, isOutlier := value < (q25 - 4 * iqrVal) | value > (q75 + 4 * iqrVal)]

# Per-dataType outlier summary
formatTable(
  df[, .(totalRows= .N, outliers= sum(isOutlier, na.rm= T),
         pctOutlier= round(100 * mean(isOutlier, na.rm= T), 3)), by= dataType],
  "Outlier Detection Summary (4xIQR) — Flagged, Not Removed"
)

# Analytical subsets ----
## Use only aggregate (-ALL) demand series to avoid double-counting ----
demand <- df[dataType == "Demand" & grepl("-ALL\\.D\\.H$", seriesID)]
gen<- df[dataType == "Generation" & fuelType != "Other"]

## Top 6 BAs by total 2025 demand
topBa<- demand[, .(total= sum(value, na.rm= T)), by= baCode
][order(-total)][1:6, baCode]
demandTop<- demand[baCode %in% topBa]

## Data completeness check — expected vs actual rows ----
completenessDemand<- data.table(
  nSeries= uniqueN(demand$seriesID),
  expected= uniqueN(demand$seriesID) * 8760,
  actual= nrow(demand),
  completenessPct= round(100 * nrow(demand) / (uniqueN(demand$seriesID) * 8760), 2)
)
completenessDemand

completenessGen<- data.table(
  nSeries= uniqueN(gen$seriesID),
  expected= uniqueN(gen$seriesID) * 8760,
  actual= nrow(gen),
  completenessPct= round(100 * nrow(gen) / (uniqueN(gen$seriesID) * 8760), 2)
)
completenessGen


## Daily aggregation across all BAs - collapses 24 hourly rows into one daily row per date
dailyDemand<- demand[, .(
  totalMwh= sum(value, na.rm= T),
  meanMwh = mean(value, na.rm= T),
  maxMwh  = max(value, na.rm= T)
), by= .(date, monthN, season)]

## Hourly profile by season - collapses the full year into 24 hours x 4 seasons = 96 rows
hourlyProfile<- demand[, .(meanDemand= mean(value, na.rm= T)),
                       by= .(hour, season)]

## 2025 fuel mix shares - totals generation by fuel
fuelMix<- gen[, .(totalMwh= sum(value, na.rm= T)), by= fuelType
][, share := round(100 * totalMwh / sum(totalMwh), 1)]

formatTable(fuelMix[order(-share)], "2025 Generation Mix — Fuel Share")


# VISUALISATIONS ----
## Plot theme and colour palettes ----
themeEia<- theme_minimal(base_size= 12) +
  theme(plot.title      = element_text(face= "bold", size= 14, colour= "#0F3460"),
        plot.subtitle   = element_text(size= 10, colour= "#64748B"),
        axis.title      = element_text(size= 10),
        panel.grid.minor= element_blank(),
        plot.caption    = element_text(size= 8, colour= "#94A3B8", hjust= 0))

SEASON_COLS<- c("Winter"= "#3B82F6", "Spring"= "#10B981",
                "Summer"= "#F59E0B", "Fall"  = "#EF4444")
FUEL_COLS  <- c("Solar"= "#F59E0B", "Wind"= "#06B6D4", "NatGas"= "#6366F1",
                "Coal"= "#78716C", "Nuclear"= "#10B981", "Hydro"= "#3B82F6",
                "Battery"= "#EC4899", "Oil"= "#713F12")




## Histogram of demand values — focused on core distribution ----
# Capped at 95th percentile to reveal structure; extreme values
# (large BAs like PJM, MISO) are noted but not shown
cap <- quantile(demand$value / 1e3, 0.95, na.rm = TRUE)
hist(demand[value / 1e3 <= cap, value / 1e3],
     breaks = 80,
     col    = "#3B82F6",
     border = "white",
     main   = "Distribution of Hourly Demand — 2025 (≤ 95th Percentile)",
     xlab   = "Hourly Demand (Thousand MWh)",
     ylab   = "Frequency")


## hourly demand boxplot — cost optimisation signal ----
boxplot(value / 1e3 ~ hour, data= demand,
        col= "#EFF6FF",
        border= "#065A82",
        main= "Hourly Demand Distribution — Cost Optimisation",
        xlab= "Hour (UTC)", 
        ylab= "Demand (Thousand MWh)",
        outline= FALSE)

## peak vs trough hour quantification (cost optimisation headline)
hourlyMedians<- demand[, .(med= median(value, na.rm= T)), by= hour][order(med)]
peakVsTroughPct<- round(100 * (hourlyMedians[.N, med] - hourlyMedians[1, med]) /
                          hourlyMedians[1, med], 1)
peakVsTroughPct

## Fuel mix bar chart — ESG exposure snapshot ----
par(mar = c(5, 7, 4, 2))
bp <- barplot(fuelMix[order(totalMwh), share],
              names.arg = fuelMix[order(totalMwh), fuelType],
              horiz  = TRUE, las = 1,
              col    = FUEL_COLS[fuelMix[order(totalMwh), fuelType]],
              xlab   = "Share of Generation (%)",
              main   = "2025 Generation Mix — ESG & Carbon Exposure",
              xlim   = c(0, max(fuelMix$share) * 1.15),
              xaxt   = "n") # remove x ticks and labels
axis(1, at = c(0, max(fuelMix$share) * 1.15), labels = FALSE, tcl = 0) # y=0 line
text(x      = fuelMix[order(totalMwh), share],
     y      = bp,
     labels = paste0(fuelMix[order(totalMwh), share], "%"),
     pos    = 4, cex = 0.9, font = 2, col = "#0F3460")
par(mar = c(5, 4, 4, 2))


## daily demand time series — seasonal procurement signal ----
p5 <- ggplot(dailyDemand, aes(x = date, y = totalMwh / 1e6, colour = season)) +
  geom_line(aes(group = 1), alpha = 0.5, linewidth = 0.75) +
  geom_smooth(aes(group = 1), method = "loess", span = 0.15,
              colour = "#0F3460", se = FALSE, linewidth = 1.3) +
  scale_colour_manual(values = SEASON_COLS) +
  scale_y_continuous(labels = comma) +
  scale_x_date(breaks = seq(as.Date("2025-01-01"), as.Date("2025-12-01"), by = "month"),
               date_labels = "%b") +
  coord_cartesian(xlim = as.Date(c("2025-01-01", "2025-12-31"))) +
  labs(title    = "U.S. Grid Daily Electricity Demand — 2025",
       subtitle = "Daily total demand across all balancing authorities",
       x = "Date", y = "Total Demand (Million MWh)", colour = "Season",
       caption  = "Source: EIA Form 930") +
  themeEia
p5

##hourly demand profile by season — cheapest hours ----
p6<- ggplot(hourlyProfile,
            aes(x= hour, y= meanDemand / 1e3, colour= season, group= season)) +
  geom_line(linewidth= 1.8) + geom_point(size= 2.2) +
  scale_colour_manual(values= SEASON_COLS) +
  scale_x_continuous(breaks= seq(0, 23, 3),
                     labels= c("12am", "3am", "6am", "9am",
                               "12pm", "3pm", "6pm", "9pm")) +
  scale_y_continuous(labels= comma) +
  labs(title   = "Average Hourly Demand Profile by Season — 2025",
       subtitle= "Average hourly demand by season — each line is one season",
       x= "Hour of Day (UTC)", y= "Avg Demand (Thousand MWh)", colour= "Season",
       caption = "Source: EIA Form 930") + themeEia
p6


## demand heatmap hour x month — peak cost risk zones ----
heatHm<- demand[, .(avgMwh= mean(value, na.rm= T)), by= .(hour, monthN)]
heatHm[, monthLab := factor(month.abb[monthN], levels= month.abb)]
p7<- ggplot(heatHm, aes(x= factor(hour), y= monthLab, fill= avgMwh / 1e3)) +
  geom_tile(colour= "white", linewidth= 0.3) +
  scale_fill_gradientn(colours= c("#EFF6FF", "#3B82F6", "#1E3A8A"), labels= comma) +
  labs(title   = "Electricity Demand Heatmap — Hour x Month (2025)",
       subtitle= "Average hourly demand by month — darker = higher demand",
       x= "Hour (UTC)", y= "Month", fill= "Avg MWh (000s)",
       caption = "Source: EIA Form 930") + themeEia
p7

## solar vs wind daily — complementary portfolio signal ----
swDaily<- gen[fuelType %in% c("Solar", "Wind"),
              .(dailyMwh= sum(value, na.rm= T)), by= .(date, fuelType)]
p8 <- ggplot(swDaily, aes(x = date, y = dailyMwh / 1e6, colour = fuelType)) +
  geom_line(alpha = 0.55, linewidth = 0.6) +
  geom_smooth(method = "loess", span = 0.15, se = FALSE, linewidth = 1.6) +
  scale_colour_manual(values = c("Solar" = "#F59E0B", "Wind" = "#06B6D4")) +
  scale_x_date(breaks = seq(as.Date("2025-01-01"), as.Date("2025-12-01"), by = "month"),
               date_labels = "%b") +
  coord_cartesian(xlim = as.Date(c("2025-01-01", "2025-12-31"))) +
  labs(title    = "Solar vs Wind Generation — 2025",
       subtitle = "Daily total generation by renewable source",
       x = "Date", y = "Daily Generation (Million MWh)", colour = "Source",
       caption  = "Source: EIA Form 930") +
  themeEia
p8

## coal vs solar hourly — marginal cost window ----
csH<- gen[fuelType %in% c("Coal", "Solar"),
          .(avgMwh= mean(value, na.rm= T)), by= .(hour, fuelType)]
p9<- ggplot(csH, aes(x= hour, y= avgMwh / 1e3, fill= fuelType)) +
  geom_bar(stat= "identity", position= "dodge", width= 0.7) +
  scale_fill_manual(values= c("Coal"= "#78716C", "Solar"= "#F59E0B")) +
  scale_x_continuous(breaks= seq(0, 23, 3),
                     labels= c("12am", "3am", "6am", "9am",
                               "12pm", "3pm", "6pm", "9pm")) +
  labs(title   = "Hourly Coal vs Solar Generation — 2025",
       subtitle= "Average hourly generation by fuel type",
       x= "Hour (UTC)", y= "Avg Generation (Thousand MWh)", fill= "Fuel",
       caption = "Source: EIA Form 930") + themeEia
p9

## demand volatility — grid stress = price spike risk ----
dailyDemand[, roll7Sd := frollsd(totalMwh / 1e6, n = 7, fill = NA)]
p10 <- ggplot(dailyDemand[!is.na(roll7Sd)], aes(x = date, y = roll7Sd, colour = season)) +
  geom_line(aes(group = 1), linewidth = 0.8) +
  scale_colour_manual(values = SEASON_COLS) +
  scale_x_date(breaks = seq(as.Date("2025-01-01"), as.Date("2025-12-01"), by = "month"),
               date_labels = "%b") +
  coord_cartesian(xlim = as.Date(c("2025-01-01", "2025-12-31"))) +
  labs(title    = "Demand Volatility — Rolling 7-Day Std Deviation (2025)",
       subtitle = "Higher values = greater day-to-day demand variability",
       x = "Date", y = "7-Day Std Dev (Million MWh)", colour = "Season",
       caption  = "Source: EIA Form 930") + themeEia
p10


## weekday vs weekend demand — scheduling signal ----
p11 <- ggplot(demandTop[isOutlier == FALSE & value > 0],
              aes(x = dow, y = value / 1e3, fill = dow)) +
  geom_boxplot(outlier.shape = NA, width = 0.6) +
  scale_fill_brewer(palette = "Blues") +
  scale_y_continuous(labels = comma) +
  facet_wrap(~baCode, scales = "free_y", ncol = 3) +
  labs(title    = "Demand Distribution by Day of Week — Top 6 BAs (2025)",
       subtitle = "Box = middle 50% of hourly readings — line = median",
       x = "Day", y = "Hourly Demand (Thousand MWh)",
       caption  = "Source: EIA Form 930") + themeEia +
  theme(legend.position = "none",
        axis.text.x = element_text(angle = 45, hjust = 1))
p11

## top 6 BAs faceted — regional risk comparison ----
baD<- demandTop[, .(dailyMwh= sum(value, na.rm= T)), by= .(date, baCode)]
p12 <- ggplot(baD, aes(x = date, y = dailyMwh / 1e3, colour = baCode)) +
  geom_line(alpha = 0.55, linewidth = 0.35) +
  geom_smooth(method = "loess", span = 0.15, se = FALSE, linewidth = 1.2) +
  facet_wrap(~baCode, scales = "free_y", ncol = 2) +
  scale_x_date(breaks = seq(as.Date("2025-01-01"), as.Date("2025-12-01"), by = "month"),
               date_labels = "%b") +
  coord_cartesian(xlim = as.Date(c("2025-01-01", "2025-12-31"))) +
  scale_y_continuous(labels = comma) +
  labs(title    = "Daily Demand — Top 6 Balancing Authorities (2025)",
       subtitle = "Daily demand by balancing authority — faceted with independent y-axes",
       x = "Date", y = "Daily Demand (Thousand MWh)",
       caption  = "Source: EIA Form 930") + themeEia +
  theme(legend.position = "none", strip.text = element_text(face = "bold"))
p12

## Demand distribution by season — ridge plot ----
p13 <- ggplot(demand[isOutlier == FALSE & value > 0],
              aes(x = value / 1e3, y = season, fill = season)) +
  geom_density_ridges(alpha = 0.7, scale = 1.2, rel_min_height = 0.01) +
  scale_fill_manual(values = SEASON_COLS) +
  scale_x_continuous(labels = comma) +
  coord_cartesian(xlim = c(0, quantile(demand[isOutlier == FALSE, value / 1e3], 0.95, na.rm = TRUE))) +
  labs(title    = "Demand Distribution by Season — Ridge Plot (2025)",
       subtitle = "Wider distribution = more demand variability within that season",
       x = "Hourly Demand (Thousand MWh)", y = "Season",
       caption  = "Source: EIA Form 930") + themeEia +
  theme(legend.position = "none")
p13

## Peak demand vs volatility — grid stress predictability signal ----
dailyDemand[, peakVol := maxMwh / 1e3]
p_stress <- ggplot(dailyDemand[!is.na(roll7Sd)],
                   aes(x = peakVol, y = roll7Sd, colour = season)) +
  geom_point(alpha = 0.6, size = 1.8) +
  scale_colour_manual(values = SEASON_COLS) +
  labs(title    = "Daily Peak Demand vs Volatility — 2025",
       subtitle = "Each point is one day — clustering indicates predictable stress periods",
       x = "Daily Peak Demand (Thousand MWh)",
       y = "7-Day Rolling Std Dev (Million MWh)",
       colour = "Season",
       caption  = "Source: EIA Form 930") + themeEia
p_stress

## pearson correlation between daily peak demand and volatility
# (grid stress predictability; >= 0.5 = structurally predictable)
peakVolCor<- round(cor(dailyDemand$maxMwh, dailyDemand$roll7Sd,
                       use= "complete.obs"), 3)
peakVolCor