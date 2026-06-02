library(readxl)
library(usethis)
library(devtools)
library(plyr)
library(scales)
library(grid)
library(FactoMineR)
library(ggplot2)
library(ggbiplot)
library(factoextra)
library(dplyr)
library(ggrepel)
library(ggpubr)
library(ggarrow)
library(cowplot)



df <- read_xlsx("Z:/Projects/GACR-DFG/Paper/3/Data Analyses/Fig.S4_PCA.xlsx", sheet = "PCA_Rstudio_background")


categorical_cols <- c("Stream", "Season", "Nutrient", "Location")


df <- df %>%
  mutate(across(-all_of(categorical_cols), as.numeric))


library(tidyr) 
df <- df %>%
  mutate(across(where(is.numeric), ~replace_na(.x, 0)))


str(df[,1:8]) 

########################################################## Check ONLY season and streams

pca_season <- PCA(df[,5:296], graph = FALSE)

name <- list(name = c("SaH", "UnSaH", "ArH", "PAH", "Carb", "PhC", "LgC", "Ntg", "BIX", "B","T","A", "M", "C", "FI", "HIX", "SUVA254", "SUVA300"))


#Factor levels
df$Stream <- factor(df$Stream,
                    levels = c("NDB2", "KB1", "LYS", "PLB", "NAZ", "CEP"))

df$Season <- factor(df$Season,
                    levels = c("Spring", "Summer"))

#PCA
pca_season <- PCA(df[, 5:296], graph = FALSE)

#Variables to display
name <- list(name = c(
  "SaH", "UnSaH", "ArH", "PAH", "Carb", "PhC", "LgC", "Ntg",
  "BIX", "B", "T", "A", "M", "C", "FI", "HIX",
  "SUVA254", "SUVA300"
))


pca_season_plot <- fviz_pca_biplot(
  pca_season,
  repel = TRUE,
  label = "var",
  addEllipses = FALSE,
  loadings = TRUE,
  geom.ind = "none",
  select.var = name,
  geom.var = c("point", "text"),
  col.var = "black",
    font.family = "Century Gothic",
  labelsize = 6     
) +
    geom_point(
    aes(
      shape  = df$Season,
      colour = df$Stream
    ),
    size = 5,
    stroke = 1.5
  ) +
    scale_shape_manual(
    values = c("Spring" = 1, "Summer" = 17),
    breaks = c("Spring", "Summer"),
    drop = FALSE
  ) +
  scale_color_manual(
    values = c(
      "NDB2" = "orange",
      "KB1"  = "darkorchid4",
      "LYS"  = "firebrick3",
      "PLB"  = "lightblue",
      "NAZ"  = "hotpink3",
      "CEP"  = "sienna4"
    ),
    breaks = c("NDB2", "KB1", "LYS", "PLB", "NAZ", "CEP"),
    drop = FALSE
  ) +
  guides(
    shape  = guide_legend(title = "Season",
                          title.theme = element_text(face = "bold", size = 20)),
    colour = guide_legend(title = "Stream",
                          title.theme = element_text(face = "bold", size = 20))
  ) +
    labs(
    title = NULL,
    x = "PC1 (16.7%)",
    y = "PC2 (11.4%)"
  ) +
    theme(
    text = element_text(family = "Century Gothic"),
    legend.text  = element_text(size = 20),
    axis.text    = element_text(size = 20),
    axis.title   = element_text(size = 20, face = "bold")
  )

pca_season_plot



ggsave(
  filename = "Z:/Projects/GACR-DFG/Paper/3/Paper/New Data Analysis/New PCA/pca_all_plot.tiff", 
  plot = pca_season_plot,
  width = 8.25,
  height = 8.25,
  dpi = 300
)
