# Sample size calculation for population mean with stratified sampling (proportional allocation)

# Inputs
N <- c(1000, 2000, 1500)  # Sizes of subgroups
sigma <- 50               # Population standard deviation
E <- 5                    # Margin of error
Z <- 1.96                 # Z-score for 95% confidence

# Total population size
N_total <- sum(N)

# Total sample size
n_total <- (Z^2 * sigma^2) / E^2

# Proportional allocation
n_subgroups <- n_total * N / N_total

# Output data frame
sample_sizes <- data.frame(Subgroup = 1:length(N), 
                           Population_Size = N, 
                           Required_Sample_Size = round(n_subgroups))

# Print sample sizes
print(sample_sizes)

# Plotting sample size allocation
library(ggplot2)
p1 <- ggplot(sample_sizes, aes(x = factor(Subgroup), y = Required_Sample_Size)) +
  geom_bar(stat = "identity", fill = "steelblue") +
  labs(title = "Sample Size Allocation by Subgroup",
       x = "Subgroup",
       y = "Sample Size") +
  theme_minimal()

# Plotting experimental design (schematic)
library(grid)
library(gridExtra)

# Create a schematic plot
plot_design <- function() {
  grid.newpage()
  pushViewport(viewport(layout = grid.layout(2, 1)))
  
  # Population structure
  grid.text("Population", x = 0.5, y = 0.8, gp = gpar(fontsize = 14))
  grid.rect(x = 0.5, y = 0.7, width = 0.8, height = 0.2, gp = gpar(fill = "lightgray"))
  
  # Subgroups
  for (i in 1:length(N)) {
    grid.rect(x = 0.2 + (i-1)*0.25, y = 0.4, width = 0.2, height = 0.2, 
              gp = gpar(fill = "lightblue"))
    grid.text(paste("Subgroup", i), x = 0.2 + (i-1)*0.25, y = 0.5, gp = gpar(fontsize = 10))
  }
  
  # Samples
  for (i in 1:length(n_subgroups)) {
    grid.rect(x = 0.2 + (i-1)*0.25, y = 0.1, width = 0.15, height = 0.1, 
              gp = gpar(fill = "steelblue"))
    grid.text(paste("Sample", i), x = 0.2 + (i-1)*0.25, y = 0.15, gp = gpar(fontsize = 8))
  }
  
  grid.text("Stratified Sampling Design", x = 0.5, y = 0.9, gp = gpar(fontsize = 16, fontface = "bold"))
}

# Display plots
grid.arrange(p1, grobTree(plot_design()), ncol = 1)
