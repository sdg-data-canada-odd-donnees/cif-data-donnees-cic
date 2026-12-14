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
par(mar = c(7, 4, 4, 2) + 0.1) # par(mar = c(7, 4, 4, 2) + 0.1) vs par(mar = c(5, 10, 4, 2) + 0.1) to reverse if want to switch axis

# Create horizontal positions for SDGs
icon_positions <- seq_along(plot_scores)

# Create empty chart
plot(
  x = plot_scores, # reverse if want to switch axis
  y = icon_positions,
  type = "n",
  xlim = c(-5, 5), # reverse if want to switch axis
  ylim = c(0.5, length(plot_scores) + 0.5),
  xaxt = "n",
  yaxt = "n",
  xlab = "",
  ylab = "",
#  main = "Canada's progress towards the Sustainable Development Goals from 2015 to 2027, by goal, Canadian Indicator Framework",
  las = 1 # reverse if want to switch axis (1 vs 2))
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
  #play with Xs to make icones narrower, to be able to widden the pictore to make them square. Mostly relevent when the graph is at horizontal.
  rasterImage(
    icon,
    xleft   = plot_scores[i] - 0.25, # reverse if want to switch axis
    ybottom = icon_positions[i] - 0.45,
    xright  = plot_scores[i] + 0.25, # reverse if want to switch axis
    ytop    = icon_positions[i] + 0.45

  )
}

# ligne à 0
abline(
  v = 0, # devient h= pour horizontal. V= vertical
  col = "black",
  lwd = 1,
  lty = "dotted",
  xpd = FALSE # make it confined in plot box
)
# ligne à -2.5
abline(
  v = -2.5, # devient h= pour horizontal. V= vertical
  col = "black",
  lwd = 1,
  lty = "dotted",
  xpd = FALSE # make it confined in plot box
)
# ligne à 2.5
abline(
  v = 2.5, # devient h= pour horizontal. V= vertical
  col = "black",
  lwd = 1,
  lty = "dotted",
  xpd = FALSE # make it confined in plot box
)
# ligne à 5
abline(
  v = 5, # devient h= pour horizontal. V= vertical
  col = "black",
  lwd = 1,
  lty = "dotted",
  xpd = FALSE # make it confined in plot box
)
# ligne à -5
abline(
  v = -5, # devient h= pour horizontal. V= vertical
  col = "black",
  lwd = 1,
  lty = "dotted",
  xpd = FALSE # make it confined in plot box
)

# Draw y-axis with ticks at category boundaries
axis(
  side = 1, # reverse if want to switch axis (1 vs 2))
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
  side = 1, # reverse if want to switch axis (1 vs 2))
  at = c(-3.75, -1.25, 1.25, 3.75),
  line = 1.5,
  las = 1, # reverse if want to switch axis (1 vs 2))
  cex = 0.75
)

# Target achieved corresponds specifically to +5
mtext(
  text = "Target achieved",
  side = 1, # reverse if want to switch axis (1 vs 2))
  at = 5,
  line = 1.5,
  las = 1, # reverse if want to switch axis (1 vs 2))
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