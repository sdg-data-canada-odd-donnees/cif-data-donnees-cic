library(yaml)
library(png)

# Read the YAML file
components <- read_yaml("indicator_calculation_components.yml")

# Indicator/component codes
indicator <- names(components)

# Extract component-level scores
scores <- sapply(
  components,
  function(x) {
    if (is.null(x$score)) NA_real_ else as.numeric(x$score)
  }
)

# Extract SDG number from indicator code
# e.g. 1-2-1 -> 1, 10-3-1 -> 10
sdg <- as.integer(sub("-.*$", "", indicator))

# Indicator-level dataset
indicator_scores <- data.frame(
  indicator = indicator,
  sdg = sdg,
  score = scores,
  row.names = NULL
)

# Mean score by SDG
sdg_scores <- aggregate(
  score ~ sdg,
  data = indicator_scores,
  FUN = mean,
  na.rm = TRUE
)

names(sdg_scores)[2] <- "mean_score"

# Number of scored indicators contributing to each SDG
n_indicators <- aggregate(
  score ~ sdg,
  data = indicator_scores,
  FUN = function(x) sum(!is.na(x))
)

names(n_indicators)[2] <- "n_indicators"

# Combine results and sort SDGs 1 -> 17
sdg_scores <- merge(sdg_scores, n_indicators, by = "sdg")
sdg_scores <- sdg_scores[order(sdg_scores$sdg), ]

print(sdg_scores)


# Graph

# Order SDGs from lowest to highest score
sdg_scores <- sdg_scores[order(sdg_scores$mean_score), ]

# Create SDG labels
sdg_scores$sdg_label <- paste0("SDG ", sdg_scores$sdg)

# Use original scores (-5 to +5)
plot_scores <- sdg_scores$mean_score

# Increase left margin to make room for y-axis labels
par(mar = c(5, 10, 4, 2) + 0.1)

# Create horizontal positions for SDGs
icon_positions <- seq_along(plot_scores)

# Create empty chart
plot(
  x = icon_positions,
  y = plot_scores,
  type = "n",
  xlim = c(0.5, length(plot_scores) + 0.5),
  ylim = c(-5, 5),
  xaxt = "n",
  yaxt = "n",
  xlab = "",
  ylab = "",
  main = "Canada's progress towards the Sustainable Development Goals from 2015 to 2027, by goal, Canadian Indicator Framework",
  las = 2
)

# Allow SDG icons to appear outside plotting area
par(xpd = NA)

# Add SDG icons at their respective score levels
for (i in seq_along(icon_positions)) {

  # Build icon filename based on SDG number
  icon_file <- file.path(
    "C:\\Users\\plamjer\\Documents\\cif-data-donnees-cic\\Outils\\SDG icones\\EN",
    sprintf("E_WEB_%02d.png", sdg_scores$sdg[i])
  )

  # Read icon
  icon <- readPNG(icon_file)

  # Add icon centered at its actual mean score
  rasterImage(
    icon,
    xleft   = icon_positions[i] - 0.45,
    ybottom = plot_scores[i] - 0.45,
    xright  = icon_positions[i] + 0.45,
    ytop    = plot_scores[i] + 0.45
  )
}

# Draw horizontal reference line at -5
#abline(
#  h = 0,
#  col = "black",
#  lwd = 1
#)

# Draw y-axis with ticks at category boundaries
axis(
  side = 2,
  at = c(-5, -2.5, 0, 2.5, 5),
  labels = FALSE
)

# Add classification labels
mtext(
  text = c(
    "Deterioration",
    "Limited progress",
    "Progress made but\nacceleration needed",
    "On track"
  ),
  side = 2,
  at = c(-3.75, -1.25, 1.25, 3.75),
  line = 1.5,
  las = 2,
  cex = 0.75
)

# Target achieved corresponds specifically to +5
mtext(
  text = "Target achieved",
  side = 2,
  at = 5,
  line = 1.5,
  las = 2,
  cex = 0.75
)

# Add diagonal arrow showing increasing progress
#arrows(
#  x0 = min(icon_positions),
#  y0 = -4.5,
#  x1 = max(icon_positions),
#  y1 = 4.5,
#  length = 0.12,
#  lwd = 2,
#  col = "black"
#)

# Restore clipping
par(xpd = FALSE)