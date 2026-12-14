# Load the required variables
data <- airquality[, c("Temp", "Ozone", "Solar.R")]

# Check missing values
cat("Missing values by variable\n")
print(colSums(is.na(data)))

# Remove rows containing missing values
eda <- data[complete.cases(data), ]

cat("Rows used:", nrow(eda), "of", nrow(data), "\n\n")

# Descriptive statistics
cat("Descriptive statistics\n")
print(summary(eda))

# Calculate mean values
cat("\nMeans (rounded to 2 decimals)\n")
print(round(sapply(eda, mean), 2))

# Calculate Pearson correlations
cat("\nPearson correlations\n")
print(round(cor(eda), 3))

# Function to generate graphs
draw_eda <- function() {
  
  old_par <- par(
    mfrow = c(1, 3),
    mar = c(4.3, 4.35, 2.7, 0.7),
    mgp = c(2.5, 0.75, 0),
    las = 1,
    cex.main = 1
  )
  
  on.exit(par(old_par))
  
  # 1. Ozone vs Temperature
  plot(
    eda$Temp, eda$Ozone,
    main = "Ozone vs Temperature",
    xlab = "Temperature (F)",
    ylab = "Ozone (ppb)",
    pch = 19,
    col = "#15607A"
  )
  
  # 2. Ozone vs Solar Radiation
  plot(
    eda$Solar.R, eda$Ozone,
    main = "Ozone vs Solar Radiation",
    xlab = "Solar radiation (langley)",
    ylab = "Ozone (ppb)",
    pch = 19,
    col = "#15607A"
  )
  
  # 3. Ozone Distribution
  hist(
    eda$Ozone,
    main = "Ozone Distribution",
    xlab = "Ozone (ppb)",
    col = "#80B6C8",
    border = "white"
  )
}

# Save the graphs as a PNG image
png(
  "exp20_airquality_eda.png",
  width = 10,
  height = 3.7,
  units = "in",
  res = 300,
  pointsize = 15
)

draw_eda()
invisible(dev.off())

# Display the graphs in RStudio
draw_eda()