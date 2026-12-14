# Load the Iris dataset
measurements <- iris[, 1:4]

# Rename the columns
names(measurements) <- c(
  "Sepal length", "Sepal width",
  "Petal length", "Petal width"
)

# Define species, colours and symbols
species <- iris$Species
colours <- c("#0072B2", "#D55E00", "#00805C")
symbols <- c(16, 17, 15)
group <- as.integer(species)

# Function to draw the scatterplot matrix
draw_matrix <- function() {
  
  pairs(
    measurements,
    col = colours[group],
    pch = symbols[group],
    cex = 0.65,
    oma = c(6, 3, 6, 3)
  )
  
  # Create a full-figure plotting area
  par(
    fig = c(0, 1, 0, 1),
    oma = rep(0, 4),
    mar = rep(0, 4),
    new = TRUE
  )
  
  plot(
    0:1, 0:1,
    type = "n",
    axes = FALSE,
    ann = FALSE,
    xaxs = "i",
    yaxs = "i"
  )
  
  # Add title
  text(
    0.5, 0.955,
    "Measurements by Iris Species",
    font = 2,
    cex = 1.3
  )
  
  # Add legend
  legend(
    0.5, 0.05,
    legend = levels(species),
    col = colours,
    pch = symbols,
    horiz = TRUE,
    bty = "n",
    xjust = 0.5,
    yjust = 0.5
  )
}

# Save the scatterplot matrix as a PNG image
png("exp18_iris_matrix.png",
    width = 7, height = 6,
    units = "in", res = 300)

draw_matrix()

invisible(dev.off())

# Calculate Pearson correlation
cat("Pearson correlations (all 150 flowers)\n")
print(round(cor(measurements), 3))

# Display the graph in RStudio
draw_matrix()