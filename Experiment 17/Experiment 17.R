#Experiment 17
#Date: 12/12/2026
cars <- mtcars

image_file <- "exp17_weight_mileage.png"

draw_scatter <- function() {
  par(mar = c(4.5, 4.6, 2.8, 1), las = 1)
  
  plot(
    cars$wt, cars$mpg,
    main = "Car Weight and Fuel Mileage",
    xlab = "Weight (1,000 lb)",
    ylab = "Mileage (miles per gallon)",
    pch = 19,
    col = "#15607A",
    cex = 1.15
  )
}

# Display graph in RStudio Plots window
draw_scatter()

# Save graph as PNG file
png(image_file, width = 7, height = 4, units = "in", res = 300)
draw_scatter()
dev.off()

# Display confirmation
cat("Cars plotted:", nrow(cars), "\n")
cat("PNG saved:", file.exists(image_file), "\n")
cat("File:", image_file, "\n")
