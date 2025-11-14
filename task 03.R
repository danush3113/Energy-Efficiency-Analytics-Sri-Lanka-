# Install and load required packages
install.packages("dplyr")
library(dplyr)

# Load dataset from CSV file
Efficiency_Data <- read.csv("EED.csv")
View(Efficiency_Data)

# Define custom mode function (renamed)
find_mode <- function(x) {
  vals <- unique(x)
  vals[which.max(tabulate(match(x, vals)))]
}

# Compute descriptive stats for Cooling Load
CoolingLoad_Summary <- Efficiency_Data %>%
  summarise(
    Minimum = min(Cooling_Load, na.rm = TRUE),
    Maximum = max(Cooling_Load, na.rm = TRUE),
    Mean = mean(Cooling_Load, na.rm = TRUE),
    Median = median(Cooling_Load, na.rm = TRUE),
    Mode = find_mode(Cooling_Load)
  )
print(CoolingLoad_Summary)

# Compute descriptive stats for Surface Area
SurfaceArea_Summary <- Efficiency_Data %>%
  summarise(
    Minimum = min(Surface_Area, na.rm = TRUE),
    Maximum = max(Surface_Area, na.rm = TRUE),
    Mean = mean(Surface_Area, na.rm = TRUE),
    Median = median(Surface_Area, na.rm = TRUE),
    Mode = find_mode(Surface_Area)
  )
print(SurfaceArea_Summary)

# Compute descriptive stats for Wall Area
WallArea_Summary <- Efficiency_Data %>%
  summarise(
    Minimum = min(Wall_Area, na.rm = TRUE),
    Maximum = max(Wall_Area, na.rm = TRUE),
    Mean = mean(Wall_Area, na.rm = TRUE),
    Median = median(Wall_Area, na.rm = TRUE),
    Mode = find_mode(Wall_Area)
  )
print(WallArea_Summary)

# Compute descriptive stats for Roof Area
RoofArea_Summary <- Efficiency_Data %>%
  summarise(
    Minimum = min(Roof_Area, na.rm = TRUE),
    Maximum = max(Roof_Area, na.rm = TRUE),
    Mean = mean(Roof_Area, na.rm = TRUE),
    Median = median(Roof_Area, na.rm = TRUE),
    Mode = find_mode(Roof_Area)
  )
print(RoofArea_Summary)

# Central tendency measures
Central_Tendency_Stats <- Efficiency_Data %>%
  summarise(
    Cooling_Mean = mean(Cooling_Load, na.rm = TRUE),
    Cooling_Median = median(Cooling_Load, na.rm = TRUE),
    Cooling_SD = sd(Cooling_Load, na.rm = TRUE),
    
    Surface_Mean = mean(Surface_Area, na.rm = TRUE),
    Surface_Median = median(Surface_Area, na.rm = TRUE),
    Surface_SD = sd(Surface_Area, na.rm = TRUE),
    
    Wall_Mean = mean(Wall_Area, na.rm = TRUE),
    Wall_Median = median(Wall_Area, na.rm = TRUE),
    Wall_SD = sd(Wall_Area, na.rm = TRUE),
    
    Roof_Mean = mean(Roof_Area, na.rm = TRUE),
    Roof_Median = median(Roof_Area, na.rm = TRUE),
    Roof_SD = sd(Roof_Area, na.rm = TRUE)
  )
print(Central_Tendency_Stats)

# Visual distribution for Cooling Load
attach(Efficiency_Data)

# Cooling Load
png("cooling_load_hist.png", width = 800, height = 600)
hist(Cooling_Load, main = "Histogram of Cooling Load", prob = TRUE,
     xlab = "Cooling Load", ylab = "Density")
curve(dnorm(x, mean = mean(Cooling_Load, na.rm = TRUE),
            sd = sd(Cooling_Load, na.rm = TRUE)), add = TRUE)
dev.off()

# Surface Area
png("surface_area_hist.png", width = 800, height = 600)
hist(Surface_Area, main = "Histogram of Surface Area", prob = TRUE,
     xlab = "Surface Area", ylab = "Density")
curve(dnorm(x, mean = mean(Surface_Area, na.rm = TRUE),
            sd = sd(Surface_Area, na.rm = TRUE)), add = TRUE)
dev.off()

# Wall Area
png("wall_area_hist.png", width = 800, height = 600)
hist(Wall_Area, main = "Histogram of Wall Area", prob = TRUE,
     xlab = "Wall Area", ylab = "Density")
curve(dnorm(x, mean = mean(Wall_Area, na.rm = TRUE),
            sd = sd(Wall_Area, na.rm = TRUE)), add = TRUE)
dev.off()

# Roof Area
png("roof_area_hist.png", width = 800, height = 600)
hist(Roof_Area, main = "Histogram of Roof Area", prob = TRUE,
     xlab = "Roof Area", ylab = "Density")
curve(dnorm(x, mean = mean(Roof_Area, na.rm = TRUE),
            sd = sd(Roof_Area, na.rm = TRUE)), add = TRUE)
dev.off()

install.packages('Rcmdr')
library('Rcmdr')
