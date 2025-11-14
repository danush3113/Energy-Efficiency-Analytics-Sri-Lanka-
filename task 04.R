# Attach dataset
attach(Efficiency_Data)

# Convert Orientation to factor
Efficiency_Data$Orientation <- as.factor(Efficiency_Data$Orientation)

# Perform One-Way ANOVA
anova_result <- aov(Cooling_Load ~ Orientation, data = Efficiency_Data)
anova_result
summary(anova_result)

# Cooling Load vs Building Orientation - Boxplot
png("cooling_load_vs_orientation.png", width = 800, height = 600)
boxplot(Cooling_Load ~ Orientation, data = Efficiency_Data,
        main = "Cooling Load vs Building Orientation",
        xlab = "Building Orientation",
        ylab = "Cooling Load")
dev.off()
