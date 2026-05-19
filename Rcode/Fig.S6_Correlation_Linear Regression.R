library(readxl)
library(dplyr)
library(ggplot2)
library(patchwork)
library(extrafont)

my_font <- "Century Gothic"

file_path <- "Z:/Projects/GACR-DFG/Paper/3/Paper/New Data Analysis/Successful Experiments/3- Correlation Matrix/Data_SpearmanCorrelation.xlsx"
df_NO3 <- read_excel(file_path, sheet = "Correlation NO3")


stream_colors <- c(
  "CEP"  = "darkorange4",
  "NDB2" = "orange",
  "LYS"  = "red3",
  "KB1"  = "darkorchid3",
  "NAZ"  = "pink",
  "PLB"  = "lightblue"
)

season_shapes <- c(
  "Spring" = 1,   # open circle
  "Summer" = 17   # filled triangle
)

fmt_p <- function(p) {
  if (p < 0.05) "< 0.05" else sprintf("= %.3f", p)
}


make_scatter <- function(df, xvar, xlab_expr, show_yaxis = TRUE, show_legend = FALSE) {
  
  d <- df %>% filter(!is.na(Slope), !is.na(.data[[xvar]]))
  
  cp <- cor.test(d[[xvar]], d$Slope, method = "pearson", exact = FALSE)
  
  ann <- sprintf(
    "R = %.3f (p %s)",
    unname(cp$estimate), fmt_p(cp$p.value)
  )
  
  p <- ggplot(d, aes(x = .data[[xvar]], y = Slope,
                     color = Stream, shape = Season)) +
    
    geom_smooth(method = "lm", se = FALSE, linewidth = 1.2,
                color = "black", linetype = "dashed",
                inherit.aes = FALSE,
                aes(x = .data[[xvar]], y = Slope)) +
    
    geom_point(size = 5, stroke = 1.2, alpha = 0.8) +
    
    scale_color_manual(values = stream_colors,
                       breaks = names(stream_colors)) +
    
    scale_shape_manual(values = season_shapes,
                       breaks = names(season_shapes)) +
    
    annotate(
      "text",
      x = -Inf, y = Inf,
      label    = ann,
      hjust    = -0.05, vjust = 1.6,
      family   = my_font,
      size     = 9,
      fontface = "bold",
      color    = "black"
    ) +
    
    labs(x = xlab_expr, y = NULL,
         color = "Stream", shape = "Season") +
    
    theme_bw(base_size = 30, base_family = my_font) +
    
    theme(
      axis.title.x     = element_text(face = "bold", size = 36),
      axis.text        = element_text(size = 28),
      panel.grid       = element_blank(),
      
      plot.margin = if (show_yaxis) {
        unit(c(0.3, 1.5, 0.3, 0.3), "cm")
      } else {
        unit(c(0.3, 0.3, 0.3, 1.5), "cm")
      },
      
      legend.position  = if (show_legend) "right" else "none",
      legend.title     = element_text(face = "bold", size = 32),
      legend.text      = element_text(size = 30),
      legend.key.size  = unit(1.2, "cm"),
      legend.spacing.y = unit(0.3, "cm")
    ) +
    
    guides(
      color = guide_legend(override.aes = list(size = 5), order = 1),
      shape = guide_legend(override.aes = list(size = 5), order = 2)
    )
  
  if (!show_yaxis) {
    p <- p + theme(axis.text.y  = element_blank(),
                   axis.ticks.y = element_blank())
  }
  
  p
}



xlabs <- list(
  DOC_DON = "DOC:DON",
  DOC_TN  = "DOC:TN",
  DON_DOP = "DON:DOP",
  DOC_DOP = "DOC:DOP",
  FI      = "FI",
  BIX     = "BIX",
  A       = "Peak A",
  M       = "Peak M",
  C       = "Peak C"
)

vars <- names(xlabs)


#Plots

plots <- lapply(seq_along(vars), function(i) {
  show_y      <- (i %% 2 == 1)
  show_legend <- (i == length(vars))
  make_scatter(df_NO3, vars[i], xlabs[[vars[i]]],
               show_yaxis = show_y, show_legend = show_legend)
})


combined <- wrap_plots(plots, ncol = 2) +
  plot_layout(guides = "collect")

y_label <- expression(bold(m[NO[3]^"-" * "-N-" * DON]))

final_plot <- wrap_elements(combined) +
  labs(tag = y_label) +
  theme(
    plot.tag          = element_text(angle = 90, size = 36, face = "bold"),
    plot.tag.position = "left"
  )

final_plot




save_path <- "Z:/Projects/GACR-DFG/Paper/3/Paper/New Data Analysis/Successful Experiments/Slope vs. stoich parameters"

ggsave(
  filename = paste0(save_path, "/Slope_Ratios_Pearson.tiff"),
  plot     = final_plot,
  width    = 18,
  height   = 22,
  dpi      = 600
)