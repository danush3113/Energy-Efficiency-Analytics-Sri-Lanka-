# Attach dataset
attach(Efficiency_Data)

# Normality Tests
shapiro.test(Efficiency_Data$Cooling_Load)
shapiro.test(Efficiency_Data$Surface_Area)
shapiro.test(Efficiency_Data$Wall_Area)
shapiro.test(Efficiency_Data$Roof_Area)

# Spearman Correlation Tests
cor.test(Efficiency_Data$Cooling_Load, Efficiency_Data$Surface_Area, method = "spearman")
cor.test(Efficiency_Data$Cooling_Load, Efficiency_Data$Wall_Area, method = "spearman")
cor.test(Efficiency_Data$Cooling_Load, Efficiency_Data$Roof_Area, method = "spearman")

# Scatter Plots with Regression Lines

# Cooling Load vs Surface Area
png("cooling_vs_surface.png", width = 800, height = 600)
plot(Efficiency_Data$Cooling_Load ~ Efficiency_Data$Surface_Area,
     main = "Cooling Load vs Surface Area",
     xlab = "Surface Area (ft²)", ylab = "Cooling Load (BTU)")
abline(lm(Cooling_Load ~ Surface_Area, data = Efficiency_Data), col = "blue", lwd = 2)
dev.off()

# Cooling Load vs Wall Area
png("cooling_vs_wall.png", width = 800, height = 600)
plot(Efficiency_Data$Cooling_Load ~ Efficiency_Data$Wall_Area,
     main = "Cooling Load vs Wall Area",
     xlab = "Wall Area (ft²)", ylab = "Cooling Load (BTU)")
abline(lm(Cooling_Load ~ Wall_Area, data = Efficiency_Data), col = "blue", lwd = 2)
dev.off()

# Cooling Load vs Roof Area
png("cooling_vs_roof.png", width = 800, height = 600)
plot(Efficiency_Data$Cooling_Load ~ Efficiency_Data$Roof_Area,
     main = "Cooling Load vs Roof Area",
     xlab = "Roof Area (ft²)", ylab = "Cooling Load (BTU)")
abline(lm(Cooling_Load ~ Roof_Area, data = Efficiency_Data), col = "blue", lwd = 2)
dev.off()

# Regression Analyses

# Simple Linear Regression
cooling_surface_model <- lm(Cooling_Load ~ Surface_Area, data = Efficiency_Data)
summary(cooling_surface_model)

cooling_wall_model <- lm(Cooling_Load ~ Wall_Area, data = Efficiency_Data)
summary(cooling_wall_model)

cooling_roof_model <- lm(Cooling_Load ~ Roof_Area, data = Efficiency_Data)
summary(cooling_roof_model)

# Multiple Linear Regression
multi_model <- lm(Cooling_Load ~ Surface_Area + Wall_Area + Roof_Area, data = Efficiency_Data)
summary(multi_model)

# Correlation Matrix
cor(Efficiency_Data[, c("Surface_Area", "Wall_Area", "Roof_Area")])

# Q-Q Plots for Normality

png("QQ_Cooling_Load.png", width = 800, height = 600)
qqnorm(Efficiency_Data$Cooling_Load, main = "Q-Q Plot: Cooling Load")
qqline(Efficiency_Data$Cooling_Load, col = "blue", lwd = 2)
dev.off()

png("QQ_Surface_Area.png", width = 800, height = 600)
qqnorm(Efficiency_Data$Surface_Area, main = "Q-Q Plot: Surface Area")
qqline(Efficiency_Data$Surface_Area, col = "blue", lwd = 2)
dev.off()

png("QQ_Wall_Area.png", width = 800, height = 600)
qqnorm(Efficiency_Data$Wall_Area, main = "Q-Q Plot: Wall Area")
qqline(Efficiency_Data$Wall_Area, col = "blue", lwd = 2)
dev.off()

png("QQ_Roof_Area.png", width = 800, height = 600)
qqnorm(Efficiency_Data$Roof_Area, main = "Q-Q Plot: Roof Area")
qqline(Efficiency_Data$Roof_Area, col = "blue", lwd = 2)
dev.off()

# Q-Q Plot for Multiple Regression Residuals
png("QQ_Residuals_Multiple_Regression.png", width = 800, height = 600)
qqnorm(residuals(multi_model), main = "Q-Q Plot: Residuals of Multiple Regression")
qqline(residuals(multi_model), col = "blue", lwd = 2)
dev.off()

# Scatterplot Matrix (GGally)
library(GGally)

vars <- Efficiency_Data[, c("Cooling_Load", "Surface_Area", "Wall_Area", "Roof_Area")]

png("Scatterplot_Matrix_Professional.png", width = 1200, height = 1000)
ggpairs(vars,
        title = "Scatterplot Matrix for Building Features and Cooling Load",
        upper = list(continuous = wrap("cor", size = 4)),
        lower = list(continuous = wrap("points", alpha = 0.6, size = 1.5)), 
        diag = list(continuous = wrap("densityDiag")))
dev.off()


