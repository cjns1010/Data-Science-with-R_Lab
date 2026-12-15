#Experiment 20
#Date: 15/12/2026

data <- airquality[, c("Temp", "Ozone", "Solar.R")]

cat("Missing values by variable\n")
print(colSums(is.na(data)))

# Use complete cases
eda <- data[complete.cases(data), ]

cat("Rows used:", nrow(eda), "of", nrow(data), "\n\n")

cat("Descriptive statistics\n")
print(summary(eda))

cat("\nMeans (rounded to 2 decimals)\n")
print(round(sapply(eda, mean), 2))

cat("\nPearson correlations\n")
print(round(cor(eda), 3))

# Function to draw all three graphs
draw_plots <- function() {
  
  par(
    mfrow = c(1, 3),
    mar = c(4.3, 4.35, 2.7, 0.7),
    mgp = c(2.5, 0.75, 0),
    las = 1,
    cex.main = 1
  )
  
  # Graph 1: Ozone vs Temperature
  plot(
    eda$Temp, eda$Ozone,
    main = "Ozone vs Temperature",
    xlab = "Temperature (F)",
    ylab = "Ozone (ppb)",
    pch = 19,
    col = "#15607A"
  )
  
  # Graph 2: Ozone vs Solar Radiation
  plot(
    eda$Solar.R, eda$Ozone,
    main = "Ozone vs Solar Radiation",
    xlab = "Solar radiation (langley)",
    ylab = "Ozone (ppb)",
    pch = 19,
    col = "#15607A"
  )
  
  # Graph 3: Ozone Distribution
  hist(
    eda$Ozone,
    main = "Ozone Distribution",
    xlab = "Ozone (ppb)",
    col = "#80B6C8",
    border = "white"
  )
}

# Display graphs in RStudio Plots window
draw_plots()

# Save graphs as PNG
png(
  "exp20_airquality_eda.png",
  width = 10,
  height = 3.7,
  units = "in",
  res = 300,
  pointsize = 15
)

draw_plots()
dev.off()

# Confirmation
cat("\nPNG saved:", file.exists("exp20_airquality_eda.png"), "\n")
cat("File: exp20_airquality_eda.png\n")
