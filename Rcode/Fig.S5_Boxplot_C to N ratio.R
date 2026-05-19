library(ggplot2)
library(extrafont)

my_font <- "Century Gothic"


ntg_data <- data.frame(
  Comp_Group = paste0("Ntg ", 1:66),
  CN_ratio = c(17, 16, 2, 4, 6, 16, 3.375, 10, 3.37, 4, 4, 11, 21, 8, 12, 9, 6, 5, 7, 6,
               7, 10, 6.25, 11, 8, 9, 3, 6, 9, 14, 11, 4.333333333, 8.5, 24, 2, 12, 16, 19,
               7, 12, 12, 5.5, 2, 1, 2.25, 7, 8, 1.75, 4, 10, 3, 0.3333, 8, 6, 6, 3, 3, 12,
               8, 5, 4, 7, 6, 9, 9, 4)
)


ntg_data$Category <- "Ntg"


ntg_data$Shape_Type <- ifelse(ntg_data$CN_ratio > 1, "C:N > 1", "C:N < 1")


p_ntg <- ggplot(ntg_data, aes(x = Category, y = CN_ratio)) +
  
  geom_boxplot(fill = "#cfe2f3", alpha = 0.6, outlier.shape = NA, width = 0.4) +
  
  geom_jitter(aes(shape = Shape_Type), width = 0.1, size = 4, alpha = 0.8, color = "black") +
  
  scale_shape_manual(values = c("C:N > 1" = 4, "C:N < 1" = 16)) +  # 4 = X, 16 = circle
  
  labs(
    y = "C:N",
    shape = ""
  ) +
  
  theme_bw(base_size = 30, base_family = my_font) +
  theme(
    axis.title.y = element_text(face = "bold", size = 30, family = my_font),
    axis.title.x = element_blank(),
    axis.text.x = element_text(size = 28, family = my_font, face = "bold"),
    axis.text.y = element_text(size = 28, family = my_font),
    legend.title = element_text(face = "bold", size = 28, family = my_font),
    legend.text = element_text(size = 26, family = my_font),
    legend.position = "right",
    panel.grid.minor = element_blank(),
    plot.margin = margin(20, 20, 20, 20)
  )

print(p_ntg)


ggsave("Z:/Projects/GACR-DFG/Paper/3/Data Analyses/H2 - DOC_DON Carb_Ntg/CN_ratio_boxplot.png", p_ntg, width = 10, height = 10, dpi = 600)
