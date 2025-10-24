# **************************************************************************** #
# Purpose: Creating a Composite Pride Flag, in celebration of the pride (Aug 23)
# Author: Njoki Njuki
# Date: 13.08.2025
# **************************************************************************** #


# Load necessary libraries----
library(ggplot2)
library(dplyr)
library(here)

# Define a helper function to create horizontal stripes ----
make_stripes <- function(xmin, xmax, y_bottom, y_top, colors, proportions = NULL) {
  # Count the number of colors provided
  n <- length(colors)
  # If no proportions are given, use equal proportions for each color
  if (is.null(proportions)) proportions <- rep(1/n, n)
  # Normalize proportions so they sum to 1
  proportions <- proportions / sum(proportions)
  # Calculate the height of each stripe based on proportions
  heights <- proportions * (y_top - y_bottom)
  # Calculate the bottom y-coordinate for each stripe
  ymins <- c(y_bottom, head(cumsum(heights) + y_bottom, -1))
  # Calculate the top y-coordinate for each stripe
  ymaxs <- ymins + heights
  # Create a tibble (data frame) with stripe coordinates and colors
  tibble(xmin = xmin, xmax = xmax, ymin = ymins, ymax = ymaxs, fill = colors)
}

# Colours ----
## Define the 6 rainbow colors used in the main flag ----
rainbow_6 <- c("#E40303", "#FF8C00", "#FFED00", "#008026", "#004DFF", "#750787")

## Define additional colors used in chevrons and symbols ----
black <- "#000000"
brown <- "#613915"
trans_lb <- "#55CDFC"
trans_pk <- "#F5A9B8"
white <- "#FFFFFF"
yellow <- "#FCF434"
purple <- "#7F00FF"

# Bottom flags ----
## Define colors and proportions for the Bi flag ----
bi_cols <- c("#D60270", "#9B4F96", "#0038A8")
bi_props <- c(0.4, 0.2, 0.4)

## Define colors for the Nonbinary flag ----
nonbinary_cols <- c("#FCF434", "#FFFFFF", "#9C59D1", "#2C2C2C")

# Define colors for the Lesbian flag ----
lesbian_cols <- c("#D52D00", "#FF9A56", "#FFFFFF", "#D162A4", "#A30262")

# Main rainbow stripes
# Define a helper function to create horizontal stripes
main_stripes <- make_stripes(0, 3, 0.5, 2.0, rainbow_6)

# Chevron polygons ----
# Define a function to create chevron polygons
chevron <- function(apex_x, col) {
  # Create a tibble (data frame) with stripe coordinates and colors
  tibble(
    x = c(0, 0, apex_x),
    y = c(0.5, 2.0, 1.25),
    fill = col,
    group = paste0(col, "_", apex_x)
  )
}

# Create layered chevrons for black, brown, and trans colors
chevrons <- bind_rows(
  chevron(1.40, black),
  chevron(1.25, brown),
  chevron(1.10, trans_lb),
  chevron(1.00, trans_pk),
  chevron(0.90, white),
  chevron(0.80, trans_pk),
  chevron(0.70, trans_lb)
)

# Intersex triangle ----
# Create the yellow triangle representing intersex identity
intersex_triangle <- chevron(0.60, yellow)

# Bottom mini flags ----
# Define a helper function to create horizontal stripes
bi_flag <- make_stripes(0.00, 1.00, 0.00, 0.50, bi_cols, bi_props)
# Define a helper function to create horizontal stripes
nb_flag <- make_stripes(1.00, 2.00, 0.00, 0.50, nonbinary_cols)
# Define a helper function to create horizontal stripes
les_flag <- make_stripes(2.00, 3.00, 0.00, 0.50, lesbian_cols)

# Emoji labels ----
# Create a tibble (data frame) with stripe coordinates and colors
emoji_labels <- tibble(
  x = c(0.5, 1.5, 2.5),
  y = c(0.25, 0.25, 0.25),
  label = c("😊", "😉", "🥰")
)

# Plot ----
# Begin constructing the ggplot object
(p <- ggplot() +
  # Add colored rectangles for stripes
  geom_rect(data = main_stripes, aes(xmin = xmin, xmax = xmax, ymin = ymin, ymax = ymax, fill = fill), color = NA) +
  # Add chevron and triangle polygons
  geom_polygon(data = chevrons, aes(x = x, y = y, group = group, fill = fill), color = NA) +
  # Add chevron and triangle polygons
  geom_polygon(data = intersex_triangle, aes(x = x, y = y, group = group, fill = fill), color = NA) +
  # Add the purple circle for intersex symbol
  geom_point(aes(x = 0.30, y = 1.25), shape = 21, size = 25, fill = NA, color = purple, stroke = 3) +
  # Add colored rectangles for stripes
  geom_rect(data = bi_flag, aes(xmin = xmin, xmax = xmax, ymin = ymin, ymax = ymax, fill = fill), color = NA) +
  # Add colored rectangles for stripes
  geom_rect(data = nb_flag, aes(xmin = xmin, xmax = xmax, ymin = ymin, ymax = ymax, fill = fill), color = NA) +
  # Add colored rectangles for stripes
  geom_rect(data = les_flag, aes(xmin = xmin, xmax = xmax, ymin = ymin, ymax = ymax, fill = fill), color = NA) +
  # Add emojis to the bottom flags
  geom_text(data = emoji_labels, aes(x = x, y = y, label = label), size = 8) +
  # Add the 'Love is Love' text below the flags
  annotate("text", x = 1.5, y = -0.1, label = "Love is Love", size = 10, fontface = "bold", colour = "#000000") +
  # Add a white separator line above the bottom flags
  annotate("segment", x = 0, xend = 3, y = 0.5, yend = 0.5, size = 0.3, colour = "#FFFFFF") +
  # Set equal aspect ratio and coordinate limits
  coord_equal(xlim = c(0, 3), ylim = c(-0.2, 2), expand = FALSE) +
  # Use fill colors as defined without mapping
  scale_fill_identity() +
  # Remove all default plot elements
  theme_void() +
  # Set plot margins
  theme(plot.margin = margin(6, 6, 6, 6)))


# Save to file (PNG & PDF) ----
ggsave(here("results", "composite_pride_flag.png"), plot = p, width = 12, height = 8, dpi = 300, bg = "white")
ggsave(here("results", "composite_pride_flag.pdf"), plot = p, width = 12, height = 8, device = cairo_pdf, bg = "white")
