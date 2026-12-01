library(readxl)
library(ggpubr)
library(ggplot2)
library(extrafont)
library(scales)


my_font <- "Century Gothic"

# Excel file path
excel_path <- "Z:/Projects/GACR-DFG/Paper/3/Paper/New Data Analysis/Successful Experiments/Supplementary Mat. - DOC_NO3 and DOC_PO4/Fig.3- Correlation_Phosphate_Spring.xlsx"

# Sheets and colors
streams <- c("CEP", "NDB2", "KB1")
colors  <- c("darkorange4", "orange", "darkorchid3")
names(colors) <- streams

# Folder to save plots
save_path <- "Z:/Projects/GACR-DFG/Paper/3/Paper/New Data Analysis/Successful Experiments/Supplementary Mat. - DOC_NO3 and DOC_PO4"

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
  x <- data$P_ugPL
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
  p_individual <- ggscatter(data, x = "P_ugPL", y = "DOC",
                            add = "reg.line",
                            conf.int = FALSE,
                            cor.coef = FALSE,
                            color = color,
                            palette = color) +
    labs(
      x = expression(PO[4]^"3-"~"(\u03bcg "*L^-1*")"),
      y = expression("DOC (mg "*L^-1*")")
    ) +
    scale_x_continuous(labels = number_format(accuracy = 1)) +
    #Expand y upper limit by 15% to accommodate stream name and equation
    scale_y_continuous(labels = number_format(accuracy = 0.1),
                       limits = c(y_min, y_max * 1.05)) +
    #Regression equation — raised to 1.08
    annotate("text",
             x      = x_min,
             y      = y_max * 1.03,
             label  = eq_label,
             hjust  = 0,
             vjust  = 1,
             family = my_font,
             size   = annotation_size) +
    #Stream name
    annotate("text",
             x        = x_center,
             y        = y_max * 1.05,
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
      axis.text.y  = element_text(size = axis_text_size),
      plot.margin  = margin(t = 20, r = 5, b = 5, l = 5)
    )
  

    p_combined <- p_individual +
    labs(x = "", y = "") +
    theme(legend.position = "none")
  
  plot_list[[sheet_name]] <- p_combined
}


combined_plots_only <- ggarrange(
  plot_list[["NDB2"]],
  plot_list[["KB1"]],
  plot_list[["CEP"]],
  ncol = 1, nrow = 3
)


combined_plots_only <- annotate_figure(
  combined_plots_only,
  left = text_grob("DOC (mg L\u207b\u00b9)", rot = 90, vjust = 1,
                   family = my_font, face = "bold", size = axis_title_size),
  bottom = text_grob("PO\u2084\u00b3\u207b-P (\u03bcg L\u207b\u00b9)",
                     family = my_font, face = "bold", size = axis_title_size,
                     vjust = 0.1)
)

combined_plots_only


ggsave(
  filename = paste0(save_path, "/PO4_DOC_Spring.tiff"),
  plot     = combined_plots_only,
  dpi      = 600,
  width    = 8,
  height   = 18
)