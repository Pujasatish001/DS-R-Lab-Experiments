# Load the built-in dataset
cars <- mtcars

# Specify the output image file
image_file <- "exp17_weight_mileage.png"

# Function to draw the scatter plot
draw_scatter <- function() {
  
  par(mar = c(4.5, 4.6, 2.8, 1), las = 1)
  
  plot(
    cars$wt,
    cars$mpg,
    main = "Car Weight and Fuel Mileage",
    xlab = "Weight (1,000 lb)",
    ylab = "Mileage (miles per gallon)",
    pch = 19,
    col = "#15607A",
    cex = 1.15
  )
}

# Save the scatter plot as a PNG image
png(image_file, width = 7, height = 4,
    units = "in", res = 300)

draw_scatter()

invisible(dev.off())

# Display the results
cat("Cars plotted:", nrow(cars), "\n")
cat("PNG saved:", file.exists(image_file), "\n")
cat("File:", image_file, "\n")

# Display the scatter plot in RStudio
draw_scatter()