#install.packages(c(
#  "rbibutils",
#  "Rdpack",
#  "reformulas",
#  "ggrepel"
#), type = "source")
#install.packages("ggpubr")
#install.packages("remotes")
#remotes::install_version("ggrepel", version = "0.9.5")


library(readxl)
library(ggpubr)
library(ggplot2)
library(extrafont)
library(scales)

# Load fonts
# loadfonts(device = "win") # only first time
my_font <- "Century Gothic"

# Excel file path
excel_path <- "Z:/Projects/GACR-DFG/Paper/3/Paper/New Data Analysis/Successful Experiments/Supplementaty Mat. - NO3 DOP/Fig.4- Correlation_Nitrate_Spring.xlsx"

# Sheets and colors
streams <- c("NDB2", "LYS")
colors <- c( "orange", "red3")
names(colors) <- streams

# Folder to save plots
save_path <- "Z:/Projects/GACR-DFG/Paper/3/Paper/New Data Analysis/Successful Experiments/Supplementaty Mat. - NO3 DOP"
# Create list to store plots for combined figure
plot_list <- list()

# Font sizes
base_font_size <- 28
axis_title_size <- 28
axis_text_size <- 28
annotation_size <- 10
stream_name_size <- 10

# Loop through sheets
for (i in seq_along(streams)) {
  sheet_name <- streams[i]
  color <- colors[i]
  
  data <- read_excel(excel_path, sheet = sheet_name)
  x <- data$NO3_mgL
  y <- data$DOP_mgPL
  
  # Linear regression
  model <- lm(y ~ x)
  summary_model <- summary(model)
  
  intercept <- round(coef(model)[1], 3)
  slope <- round(coef(model)[2], 3)
  r_value <- round(sign(slope) * sqrt(summary_model$r.squared), 3)
  
  # P-value formatting
  p_value_raw <- summary_model$coefficients[2, 4]
  if (p_value_raw <= 0.05) {
    p_label <- "p ≤ 0.05"
  } else {
    p_label <- paste0("p = ", signif(p_value_raw, 3))
  }
  
  eq_label <- paste0("y = ", slope, " * x + ", intercept,
                     "\nR = ", r_value, ", ", p_label)
  
  # 1️⃣ Individual plot with axes and stream name on top-center
  p_individual <- ggscatter(data, x = "NO3_mgL", y = "DOP_mgPL",
                            add = "reg.line",
                            conf.int = FALSE,
                            cor.coef = FALSE,
                            color = color,
                            palette = color) +
    labs(
      x = expression(NO[3]^"-"~"(mg "*L^-1*")"),
      y = expression("DOP (mg "*L^-1*")")
    ) +
    scale_x_continuous(labels = number_format(accuracy = 0.01)) +
    scale_y_continuous(labels = number_format(accuracy = 0.001)) +
    # Regression equation top-left
    annotate("text",
             x = min(x, na.rm = TRUE),
             y = max(y, na.rm = TRUE),
             label = eq_label,
             hjust = 0,
             vjust = 1,
             family = my_font,
             size = annotation_size) +
    # Stream name top-center
    annotate("text",
             x = mean(range(x, na.rm = TRUE)),
             y = max(y, na.rm = TRUE) * 1.05,
             label = sheet_name,
             color = color,
             fontface = "bold",
             hjust = 0.5,
             family = my_font,
             size = stream_name_size) +
    theme(
      text = element_text(family = my_font, size = base_font_size),
      axis.title.x = element_text(size = axis_title_size, face = "bold"),
      axis.title.y = element_text(size = axis_title_size, face = "bold"),
      axis.text.x = element_text(size = axis_text_size),
      axis.text.y = element_text(size = axis_text_size)
    )
  
  # Save individual plot
#  ggsave(
#    filename = paste0(save_path, "/", sheet_name, "_NO3_LinearRegression.jpg"),
#    plot = p_individual,
#    dpi = 300,
#    width = 8, height = 6
#  )
  
  # 2️⃣ Individual plot for combined figure (remove axis labels)
  p_combined <- p_individual +
    labs(x = "", y = "") +
    theme(legend.position = "none")
  
  plot_list[[sheet_name]] <- p_combined
}

# Combine plots in desired order (3 rows x 2 columns)
combined_plots_only <- ggarrange(
    plot_list[["NDB2"]],
    plot_list[["LYS"]],
    ncol = 1, nrow = 2
)

# Add shared bold axis labels for combined figure
combined_plots_only <- annotate_figure(
  combined_plots_only,
  left = text_grob("DOP (mg L⁻¹)", rot = 90, vjust = 1,
                   family = my_font, face = "bold", size = axis_title_size),
  bottom = text_grob(expression(bold(NO[3]^"-"~"-N (mg"~L^"-1"*")")), 
                     family = my_font,
                     size = axis_title_size)
)

combined_plots_only

# Save combined figure
ggsave(
  filename = paste0(save_path, "/NO3_DOP_Spring.jpg"),
  plot = combined_plots_only,
  dpi = 300,
  width = 8, height = 12
)

cat("Saved individual plots and combined plot with stream names on top.\n")

