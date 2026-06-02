library(readxl)
library(ggpubr)
library(ggplot2)
library(extrafont)
library(scales)


my_font <- "Century Gothic"

#Excel file path
excel_path <- "Z:/Projects/GACR-DFG/Paper/3/Paper/New Data Analysis/Successful Experiments/1- Nut Add Exp Linear Regression/Fig.3- Correlation_Phosphate_Summer.xlsx"
#Sheets and colors
streams <- c("CEP", "NDB2", "LYS", "KB1", "NAZ", "PLB")
colors <- c("darkorange4", "orange", "red3", "darkorchid3", "pink", "lightblue")
names(colors) <- streams

#Folder to save plots
save_path <- "Z:/Projects/GACR-DFG/Paper/3/Paper/New Data Analysis/Successful Experiments/1- Nut Add Exp Linear Regression"

#Create list to store plots for combined figure
plot_list <- list()

#Font sizes
base_font_size <- 28
axis_title_size <- 28
axis_text_size <- 28
annotation_size <- 10
stream_name_size <- 10


for (i in seq_along(streams)) {
  sheet_name <- streams[i]
  color <- colors[i]
  
  data <- read_excel(excel_path, sheet = sheet_name)
  x <- data$P_ugPL
  y <- data$DOP_ugPL
  
  #Linear regression
  model <- lm(y ~ x)
  summary_model <- summary(model)
  
  intercept <- round(coef(model)[1], 3)
  slope <- round(coef(model)[2], 3)
  r_value <- round(sign(slope) * sqrt(summary_model$r.squared), 3)
  
  #P-value formatting
  p_value_raw <- summary_model$coefficients[2, 4]
  if (p_value_raw <= 0.05) {
    p_label <- "p ≤ 0.05"
  } else {
    p_label <- paste0("p = ", signif(p_value_raw, 3))
  }
  
  eq_label <- paste0("y = ", slope, " * x + ", intercept,
                     "\nR = ", r_value, ", ", p_label)
  

  x_range <- range(x, na.rm = TRUE)
  y_range <- range(y, na.rm = TRUE)
  
  y_max_extended <- y_range[2] * 1.15  # Extra space for stream name
  x_max_extended <- x_range[2] * 1.05  # Small padding on x if needed
  
  #Individual plot with axes and stream name on top-center
  p_individual <- ggscatter(data, x = "P_ugPL", y = "DOP_ugPL",
                            add = "reg.line",
                            conf.int = FALSE,
                            cor.coef = FALSE,
                            color = color,
                            palette = color) +
    labs(
      x = expression(PO[4]^"3-"~"(μg "*L^-1*")"),
      y = expression("DOP (μg "*L^-1*")")
    ) +
    scale_x_continuous(limits = c(x_range[1], x_max_extended),
                       labels = number_format(accuracy = 1)) +
    scale_y_continuous(limits = c(y_range[1], y_max_extended),
                       labels = number_format(accuracy = 0.1)) +
    #Regression equation top-left
    annotate("text",
             x = x_range[1],
             y = y_range[2],
             label = eq_label,
             hjust = 0,
             vjust = 1,
             family = my_font,
             size = annotation_size) +
    #Stream name top-center
    annotate("text",
             x = mean(x_range),
             y = y_max_extended,
             label = sheet_name,
             color = color,
             fontface = "bold",
             hjust = 0.5,
             family = my_font,
             size = stream_name_size) +
    coord_cartesian(
      ylim = c(y_range[1], y_max_extended)
    ) +
    theme(
      text = element_text(family = my_font, size = base_font_size),
      axis.title.x = element_text(size = axis_title_size, face = "bold"),
      axis.title.y = element_text(size = axis_title_size, face = "bold"),
      axis.text.x = element_text(size = axis_text_size),
      axis.text.y = element_text(size = axis_text_size),
      plot.margin = margin(15, 15, 15, 15)
    )
  


  p_combined <- p_individual +
    labs(x = "", y = "") +
    theme(legend.position = "none")
  
  plot_list[[sheet_name]] <- p_combined
}


combined_plots_only <- ggarrange(
  plot_list[["NDB2"]], plot_list[["KB1"]],
  plot_list[["LYS"]], plot_list[["NAZ"]],
  plot_list[["CEP"]], plot_list[["PLB"]],
  ncol = 2, nrow = 3
)


combined_plots_only <- annotate_figure(
  combined_plots_only,
  left = text_grob("DOP (μg L⁻¹)", rot = 90, vjust = 1,
                   family = my_font, face = "bold", size = axis_title_size),
  bottom = text_grob("PO₄³⁻-P (μg L⁻¹)", family = my_font,
                     face = "bold", size = axis_title_size,  vjust = 0.1)
)

combined_plots_only


ggsave(
  filename = paste0(save_path, "/PO4_DOP_Summer.jpg"),
  plot = combined_plots_only,
  dpi = 300,
  width = 16, height = 18,
  limitsize = FALSE
)