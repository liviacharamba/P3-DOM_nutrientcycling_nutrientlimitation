library(readxl)
library(dplyr)
library(ggplot2)
library(reshape2)
library(extrafont)
library(patchwork)

my_font <- "Century Gothic"


file_path <- "Z:/Projects/GACR-DFG/Paper/3/Paper/New Data Analysis/Successful Experiments/3- Correlation Matrix/Fig.5- Correlation Matrix.xlsx"

no3_data <- read_excel(file_path, sheet = "Correlation NO3")
po4_data <- read_excel(file_path, sheet = "Correlation PO4")

#Building correlation matrices
build_matrices <- function(df, nutrient_label) {
  
  id_cols <- c("Stream", "Season", "Nutrient")
  response_var <- "Slope"
  
  predictor_vars <- setdiff(names(df), c(id_cols, response_var))
  
  percent_vars <- predictor_vars[grepl("\\(\\%\\)$", predictor_vars)]
  first_block  <- intersect(c("Persistence (%)", "Labile (%)"), predictor_vars)
  percent_rest <- setdiff(percent_vars, first_block)
  

  optical_block <- intersect(c("SUVA254", "E2_E3", "SR"), predictor_vars)
  

  index_block <- intersect(
    c("SUVA300", "FI", "BIX", "HIX"),
    predictor_vars
  )
  
  peak_candidates <- c("B", "T", "A", "M", "C")
  peaks_present   <- intersect(peak_candidates, predictor_vars)
  peaks_block     <- peak_candidates[peak_candidates %in% peaks_present]
  
  ratios_block <- intersect(
    c("DOC_DON", "DOC_TN", "DOC_DOP", "DOC_TP", "DON_DOP", "TN_TP"),
    predictor_vars
  )
  
  remaining <- setdiff(
    predictor_vars,
    c(ratios_block, first_block, percent_rest,
      optical_block, index_block, peaks_block)
  )
  

  y_levels <- c(
    ratios_block,
    first_block,
    percent_rest,
    optical_block,   
    index_block,
    peaks_block,
    remaining
  )
  
  
  

  safe_cor <- function(x, y, method) {
    ok <- is.finite(x) & is.finite(y)
    x <- x[ok]; y <- y[ok]
    if (length(x) < 3) return(list(est = NA, p = NA))
    ct <- suppressWarnings(cor.test(x, y, method = method))
    list(est = unname(ct$estimate), p = ct$p.value)
  }
  
  make_matrix <- function(method) {
    
    cor_mat <- matrix(
      NA, length(y_levels), 1,
      dimnames = list(y_levels, paste0(nutrient_label, "_Slope"))
    )
    p_mat <- cor_mat
    
    for (i in seq_along(y_levels)) {
      x <- df[[y_levels[i]]]
      y <- df[[response_var]]
      
      res <- safe_cor(x, y, method)
      cor_mat[i, 1] <- res$est
      p_mat[i, 1]   <- res$p
    }
    
    list(cor = cor_mat, p = p_mat)
  }
  
  list(
    y_levels = y_levels,
    spearman = make_matrix("spearman"),
    pearson  = make_matrix("pearson")
  )
}

#Heatmap
make_heatmap <- function(cor_mat, p_mat, y_levels, x_label, legend_title) {
  
  cor_melt <- melt(cor_mat)
  p_melt   <- melt(p_mat)
  cor_melt$p_value <- p_melt$value
  
  cor_melt$significance <- ifelse(
    is.na(cor_melt$p_value), "",
    ifelse(cor_melt$p_value < 0.001, "***",
           ifelse(cor_melt$p_value < 0.01,  "**",
                  ifelse(cor_melt$p_value < 0.05,  "*", "")))
  )
  
  cor_melt$label <- ifelse(
    is.na(cor_melt$value), "",
    sprintf("%.2f%s", cor_melt$value, cor_melt$significance)
  )
  
  cor_melt$Var1_label <- gsub("_", ":", cor_melt$Var1)
  
  cor_melt$Var1_label <- factor(
    cor_melt$Var1_label,
    levels = rev(gsub("_", ":", y_levels))
  )
  
  ggplot(cor_melt, aes(x = Var2, y = Var1_label, fill = value)) +
    geom_tile(color = "white", linewidth = 1.2) +
    geom_text(aes(label = label),
              family = my_font, size = 8, fontface = "bold") +
    scale_fill_gradient2(
      low = "#b2182b", mid = "white", high = "#2166ac",
      midpoint = 0, limits = c(-1, 1),
      name = legend_title, na.value = "grey95"
    ) +
    scale_x_discrete(labels = x_label, expand = c(0, 0)) +
    scale_y_discrete(
      expand = c(0, 0),
      labels = function(breaks) {
        lapply(breaks, function(b) {
          if      (b == "SUVA254")              bquote(bold(SUVA[254]))
          #else if (b == "SUVA300")              bquote(bold(SUVA[300]))
          else if (b == "FI")                   bquote(bold("Fluorescence Index (FI)"))
          else if (b == "BIX")                  bquote(bold("Biological Index (BIX)"))
          else if (b == "HIX")                  bquote(bold("Humification Index (HIX)"))
          else if (b == "B")                    bquote(bold("Peak B"))
          else if (b == "T")                    bquote(bold("Peak T"))
          else if (b == "A")                    bquote(bold("Peak A"))
          else if (b == "M")                    bquote(bold("Peak M"))
          else if (b == "C")                    bquote(bold("Peak C"))
          else                                  bquote(bold(.(b)))
        })
      }
    ) +
    labs(x = NULL, y = NULL) +
    theme_minimal(base_size = 26, base_family = my_font) +
    theme(
      axis.text.x = element_text(size = 26, face = "bold"),
      axis.text.y = element_text(size = 20, face = "bold"),
      legend.title = element_text(size = 22, face = "bold"),
      legend.text = element_text(size = 18),
      panel.grid = element_blank()
    )
}


no3_mat <- build_matrices(no3_data, "NO3")
po4_mat <- build_matrices(po4_data, "PO4")

xlab_NO3 <- c("NO3_Slope" = expression(bold(m[NO[3]^"-" * "-N-" * DON])))
xlab_PO4 <- c("PO4_Slope" = expression(bold(m[PO[4]^"3-" * "-P-" * DOP])))

#Plots

# NO3
p_NO3_s <- make_heatmap(no3_mat$spearman$cor,
                        no3_mat$spearman$p,
                        no3_mat$y_levels,
                        xlab_NO3,
                        "Spearman ρ")

p_NO3_p <- make_heatmap(no3_mat$pearson$cor,
                        no3_mat$pearson$p,
                        no3_mat$y_levels,
                        xlab_NO3,
                        "Pearson R")

# PO4
p_PO4_s <- make_heatmap(po4_mat$spearman$cor,
                        po4_mat$spearman$p,
                        po4_mat$y_levels,
                        xlab_PO4,
                        "Spearman ρ")

p_PO4_p <- make_heatmap(po4_mat$pearson$cor,
                        po4_mat$pearson$p,
                        po4_mat$y_levels,
                        xlab_PO4,
                        "Pearson R")

#Display
#print(p_NO3_s)
print(p_NO3_p)
#print(p_PO4_s)
print(p_PO4_p)


#Combine

# Assumes both share the same y_levels (predictor order)
combined_cor <- cbind(no3_mat$pearson$cor, po4_mat$pearson$cor)
combined_p   <- cbind(no3_mat$pearson$p,   po4_mat$pearson$p)

# Rename columns for display
colnames(combined_cor) <- c("NO3_Slope", "PO4_Slope")
colnames(combined_p)   <- c("NO3_Slope", "PO4_Slope")

# x-axis labels for both columns
xlab_combined <- c(
  "NO3_Slope" = expression(bold(m[NO[3]^"-" * "-N-" * DON])),
  "PO4_Slope" = expression(bold(m[PO[4]^"3-" * "-P-" * DOP]))
)

p_combined <- make_heatmap(
  combined_cor,
  combined_p,
  no3_mat$y_levels,   # shared y-axis
  xlab_combined,
  "Pearson R"
)

print(p_combined)


# ============================================================================
# SAVE FIGURES
# ============================================================================
save_path <- "Z:/Projects/GACR-DFG/Paper/3/Paper/New Data Analysis/Successful Experiments/3- Correlation Matrix"

ggsave(filename = paste0(save_path, "/Combined_Matrix.tiff"),
       p_combined, width = 12, height = 14, dpi = 600)