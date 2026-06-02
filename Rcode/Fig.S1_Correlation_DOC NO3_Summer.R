library(readxl)
library(ggpubr)
library(ggplot2)
library(extrafont)
library(scales)


my_font <- "Century Gothic"

# Excel file path
excel_path <- "Z:/Projects/GACR-DFG/Paper/3/Paper/New Data Analysis/Successful Experiments/Supplementary Mat. - DOC_NO3 and DOC_PO4/Fig.4- Correlation_Nitrate_Summer.xlsx"

# Sheets and colors
streams <- c("CEP", "NDB2", "LYS", "KB1", "NAZ", "PLB")
colors  <- c("darkorange4", "orange", "red3", "darkorchid3", "pink", "lightblue")
names(colors) <- streams

# Folder to save plots
save_path <- "Z:/Projects/GACR-DFG/Paper/3/Paper/New Data Analysis/Successful Experiments/Supplementary Mat. - DOC_NO3 and DOC_PO4"

# Create list to store plots for combined figure
plot_list <- list()

# Font sizes
base_font_size   <- 28
axis_title_size  <- 28
axis_text_size   <- 28
annotation_size  <- 10
stream_name_size <- 10


for (i in seq_along(streams)) {
  sheet_name <- streams[i]
  color      <- colors[i]
  
  data <- read_excel(excel_path, sheet = sheet_name)
  x <- data$NO3_mgL
  y <- data$DOC
  
  #Linear regression
  model         <- lm(y ~ x)
  summary_model <- summary(model)
  
  intercept <- round(coef(model)[1], 3)
  slope     <- round(coef(model)[2], 3)
  r_value   <- round(sign(slope) * sqrt(summary_model$r.squared), 3)
  
  #P-value formatting
  p_value_raw <- summary_model$coefficients[2, 4]
  if (p_value_raw <= 0.05) {
    p_label <- "p \u2264 0.05"
  } else {
    p_label <- paste0("p = ", signif(p_value_raw, 3))
  }
  
  eq_label <- paste0("y = ", slope, " * x + ", intercept,
                     "\nR = ", r_value, ", ", p_label)
  
  #Pre-compute axis limits
  y_max    <- max(y, na.rm = TRUE)
  y_min    <- min(y, na.rm = TRUE)
  x_min    <- min(x, na.rm = TRUE)
  x_center <- mean(range(x, na.rm = TRUE))
  
  #Individual plot
  p_individual <- ggscatter(data, x = "NO3_mgL", y = "DOC",
                            add = "reg.line",
                            conf.int = FALSE,
                            cor.coef = FALSE,
                            color = color,
                            palette = color) +
    labs(
      x = expression(NO[3]^"-"~"(mg "*L^-1*")"),
      y = expression("DOC (mg "*L^-1*")")
    ) +
    scale_x_continuous(labels = number_format(accuracy = 0.01)) +
    #Expand y upper limit by 15% to accommodate stream name and equation
    scale_y_continuous(labels = number_format(accuracy = 0.1),
                       limits = c(y_min, y_max * 1.15)) +
    #Regression equation, just below stream name
    annotate("text",
             x      = x_min,
             y      = y_max * 1.08,
             label  = eq_label,
             hjust  = 0,
             vjust  = 1,
             family = my_font,
             size   = annotation_size) +
    # Stream name
    annotate("text",
             x        = x_center,
             y        = y_max * 1.13,
             label    = sheet_name,
             color    = color,
             fontface = "bold",
             hjust    = 0.5,
             vjust    = 0.5,
             family   = my_font,
             size     = stream_name_size) +
    theme(
      text         = element_text(family = my_font, size = base_font_size),
      axis.title.x = element_text(size = axis_title_size, face = "bold"),
      axis.title.y = element_text(size = axis_title_size, face = "bold"),
      axis.text.x  = element_text(size = axis_text_size),
      axis.text.y  = element_text(size = axis_text_size)
    )
  


  p_combined <- p_individual +
    labs(x = "", y = "") +
    theme(legend.position = "none")
  
  plot_list[[sheet_name]] <- p_combined
}


combined_plots_only <- ggarrange(
  plot_list[["NDB2"]], plot_list[["KB1"]],
  plot_list[["LYS"]],  plot_list[["NAZ"]],
  plot_list[["CEP"]],  plot_list[["PLB"]],
  ncol = 2, nrow = 3
)


combined_plots_only <- annotate_figure(
  combined_plots_only,
  left = text_grob("DOC (mg L\u207b\u00b9)", rot = 90, vjust = 1,
                   family = my_font, face = "bold", size = axis_title_size),
  bottom = text_grob(expression(bold(NO[3]^"-"~"-N (mg"~L^"-1"*")")),
                     family = my_font, size = axis_title_size)
)

combined_plots_only


ggsave(
  filename = paste0(save_path, "/NO3_DOC_Summer.tiff"),
  plot     = combined_plots_only,
  dpi      = 600,
  width    = 16,
  height   = 18
)