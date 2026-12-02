rm(list=ls()) #Clearing Gl environment

pck<- c("tidyverse", "dplyr", "patchwork", "grid", "easyclimate",
        "ggprism", "forcats", "GGally", "MuMIn", "corrr", "ggcorrplot","ggfortify", 
        "FactoMineR", "factoextra", "ggplot2", "ggbiplot", "ggfortify", "MASS", 
        "viridis", "Hmisc", "PerformanceAnalytics") #list of packages
new_pck <- pck[!(pck %in% installed.packages()[,"Package"])] #new packages (not installed ones)
if(length(new_pck)) install.packages(new_pck) #install new packages
lapply(pck, library, character.only=T) #load all packages

setwd(dirname(rstudioapi::getSourceEditorContext()$path))
setwd('..')
getwd()

# 1.- Reading target data ####

clean_target <- read.csv("C:/Users/recup/Universidad de Alcala/IBFORRES/git_local_ibforres/Database_IBFORRES/05_outputs/03_03_result_target.csv", 
                         header = T, sep = ",") %>% dplyr::select(-X) %>% 
  mutate(site = substr(plot_id, 1, 3))

# 2.- Removing 2023 data ####
# So I can have in the same column 2022 and 2023 values

clean_target <- clean_target %>% 
  dplyr::select(-contains("_23"))

# Adding T290 defoliation info:

clean_target <- clean_target %>% 
  mutate(mean_def_obs = ifelse(tree_number == "T290", 15, mean_def_obs))

# 3.- Additional IDs ####

clean_target$pair_id <- ifelse(grepl("NAV|PEL", clean_target$plot_id) == T, "Mad-Pinpine",
                               ifelse(grepl("GUA", clean_target$plot_id) == T, "Mad-Pinsylv",
                                      ifelse(grepl("ADO|TRA|ALU", clean_target$plot_id) == T, "Gua-Pinsylv",
                                             ifelse(grepl("COR|CED", clean_target$plot_id) == T, "Ter-Pinsylv",
                                                    ifelse(grepl("RON|URZ", clean_target$plot_id) == T, "Nav-Pinsylv",
                                                           ifelse(grepl("BAS|SAR", clean_target$plot_id) == T, "Nav-Abialba",
                                                                  ifelse(grepl("FAG|OZA", clean_target$plot_id) == T, "Hue-Abialba",
                                                                         "z")))))))

clean_target$vigor_id <- ifelse(clean_target$spot_status == "coldspot",
                                "cold_healthy",
                                ifelse(clean_target$mean_def_obs < 25,
                                       "hot_healthy", "hot_damaged")) %>% 
  as.factor()

# 4.- Data corrections #####

clean_target$total_chl_fw_22 <- ifelse(clean_target$total_chl_fw_22 > 3000, NA,
                                       clean_target$total_chl_fw_22)
clean_target$xc_fw_22 <- ifelse(clean_target$xc_fw_22 > 2000, NA,
                                ifelse(clean_target$total_chl_fw_22 < 0, 
                                       NA, clean_target$xc_fw_22))
clean_target$chl_xc_22 <- ifelse(clean_target$chl_xc_22 < 0, NA,
                                 clean_target$chl_xc_22)
clean_target$chla_chlb_22 <- ifelse(clean_target$chla_chlb_22 < 0, NA,
                                    clean_target$chla_chlb_22)

clean_target$sp_id <- ifelse(clean_target$tree_number == "missing_1" | 
                               clean_target$tree_number == "missing_2",
                             "Pinsylv", clean_target$sp_id)

clean_target <- clean_target %>% 
  mutate(sp_id = factor(sp_id))

clean_target <- clean_target[!is.na(clean_target$sp_id), ]

clean_target <- clean_target %>%
  mutate(sp_id = fct_relevel(sp_id, "Abialba", "Pinsylv", "Pinpine"),
         spot_status = fct_relevel(spot_status, "Coldspot", "Hotspot"))

# Outlayers deletion:

clean_target$mean_1980 <- ifelse(clean_target$mean_1980 > 4783, NA, clean_target$mean_1980)
clean_target$mean_def_obs <- ifelse(clean_target$mean_def_obs > 60 & clean_target$sp_id == "Abialba",
                                    NA, clean_target$mean_def_obs)
clean_target$sla_22 <- ifelse(clean_target$sla_22 > 99 & clean_target$sp_id == "Pinsylv",
                              NA, clean_target$sla_22)
clean_target$total_chl_fw_22 <- ifelse(clean_target$total_chl_fw_22 < 75 & clean_target$sp_id == "Pinsylv",
                                       NA, clean_target$total_chl_fw_22)
clean_target$total_chl_fw_22 <- ifelse(clean_target$total_chl_fw_22 < 40 & clean_target$sp_id == "Pinpine",
                                       NA, clean_target$total_chl_fw_22)
clean_target$mean_def_obs <- ifelse(clean_target$mean_def_obs > 58 & clean_target$sp_id == "Pinpine",
                                    NA, clean_target$mean_def_obs)
clean_target$mean_1980 <- ifelse(clean_target$mean_1980 > 3000 & clean_target$sp_id == "Abialba" & clean_target$spot_status == "hotspot",
                                 NA, clean_target$mean_1980)

# 5.- Variable selection and tidying ####

clean_target <- clean_target %>% 
  dplyr::select(c(height, mean_1980, sla_22, percent_n, total_chl_fw_22, xc_fw_22,
                  leaf_d13c, leaf_d18o_corrected, mean_def_obs, sp_id, spot_status, pair_id))
colnames(clean_target) <- c("Height", "BAI80", "SLA", "Leaf N", "Chl.", "Car.",
                            "δ13C", "Δ18O", "Def.", "sp_id", "spot_status", "pair_id")

# 6.- Correlograms per species and sites ####
# And standardization per site!
# Abies alba:
aa_hue_cold <- clean_target %>% filter(pair_id == "Hue-Abialba" & spot_status == "Coldspot") %>% 
  mutate(across(where(is.numeric), ~ as.numeric(scale(.)))) %>% 
  ungroup() %>% dplyr::select(-c(sp_id, spot_status, pair_id))
aa_hue_hot <- clean_target %>% filter(pair_id == "Hue-Abialba" & spot_status == "Hotspot") %>% 
  mutate(across(where(is.numeric), ~ as.numeric(scale(.)))) %>% 
  ungroup() %>% dplyr::select(-c(sp_id, spot_status, pair_id))

aa_nav_cold <- clean_target %>% filter(pair_id == "Nav-Abialba" & spot_status == "Coldspot") %>% 
  mutate(across(where(is.numeric), ~ as.numeric(scale(.)))) %>% 
  ungroup() %>% dplyr::select(-c(sp_id, spot_status, pair_id))
aa_nav_hot <- clean_target %>% filter(pair_id == "Nav-Abialba" & spot_status == "Hotspot") %>% 
  mutate(across(where(is.numeric), ~ as.numeric(scale(.)))) %>% 
  ungroup() %>% dplyr::select(-c(sp_id, spot_status, pair_id))

# Pinus sylvestris:
ps_nav_cold <- clean_target %>% filter(pair_id == "Nav-Pinsylv" & spot_status == "Coldspot") %>% 
  mutate(across(where(is.numeric), ~ as.numeric(scale(.)))) %>% 
  ungroup() %>% dplyr::select(-c(sp_id, spot_status, pair_id))
ps_nav_hot <- clean_target %>% filter(pair_id == "Nav-Pinsylv" & spot_status == "Hotspot") %>% 
  mutate(across(where(is.numeric), ~ as.numeric(scale(.)))) %>% 
  ungroup() %>% dplyr::select(-c(sp_id, spot_status, pair_id))

ps_ter_cold <- clean_target %>% filter(pair_id == "Ter-Pinsylv" & spot_status == "Coldspot") %>% 
  mutate(across(where(is.numeric), ~ as.numeric(scale(.)))) %>% 
  ungroup() %>% dplyr::select(-c(sp_id, spot_status, pair_id))
ps_ter_hot <- clean_target %>% filter(pair_id == "Ter-Pinsylv" & spot_status == "Hotspot") %>% 
  mutate(across(where(is.numeric), ~ as.numeric(scale(.)))) %>% 
  ungroup() %>% dplyr::select(-c(sp_id, spot_status, pair_id))

ps_gua_cold <- clean_target %>% filter(pair_id == "Gua-Pinsylv" & spot_status == "Coldspot") %>% 
  mutate(across(where(is.numeric), ~ as.numeric(scale(.)))) %>% 
  ungroup() %>% dplyr::select(-c(sp_id, spot_status, pair_id))
ps_gua_hot <- clean_target %>% filter(pair_id == "Gua-Pinsylv" & spot_status == "Hotspot") %>% 
  mutate(across(where(is.numeric), ~ as.numeric(scale(.)))) %>% 
  ungroup() %>% dplyr::select(-c(sp_id, spot_status, pair_id))

ps_mad_cold <- clean_target %>% filter(pair_id == "Mad-Pinsylv" & spot_status == "Coldspot") %>% 
  mutate(across(where(is.numeric), ~ as.numeric(scale(.)))) %>% 
  ungroup() %>% dplyr::select(-c(sp_id, spot_status, pair_id))
ps_mad_hot <- clean_target %>% filter(pair_id == "Mad-Pinsylv" & spot_status == "Hotspot") %>% 
  mutate(across(where(is.numeric), ~ as.numeric(scale(.)))) %>% 
  ungroup() %>% dplyr::select(-c(sp_id, spot_status, pair_id))

# Pinus pinea:
pp_cold <- clean_target %>% filter(sp_id == "Pinpine" & spot_status == "Coldspot") %>% 
  group_by(pair_id) %>% 
  mutate(across(where(is.numeric), ~ as.numeric(scale(.)))) %>% 
  ungroup() %>% dplyr::select(-c(sp_id, spot_status, pair_id))
pp_hot <- clean_target %>% filter(sp_id == "Pinpine" & spot_status == "Hotspot") %>% 
  group_by(pair_id) %>% 
  mutate(across(where(is.numeric), ~ as.numeric(scale(.)))) %>% 
  ungroup() %>% dplyr::select(-c(sp_id, spot_status, pair_id))

# Function to return points and geom_smooth
# allow for the method to be changed:
# Source: https://stackoverflow.com/questions/35085261/how-to-use-loess-method-in-ggallyggpairs-using-wrap-function

my_fn <- function(data, mapping, method = "loess", span = 1.5, ...){
  p <- ggplot(data = data, mapping = mapping) + 
    geom_point(col = "#2274A5", alpha = 0.5) + 
    geom_smooth(method = method, col = "black", span = span, ...)
  p
}

# This function is from chatgpt:
cor_sig <- function(data, mapping, method = "pearson",
                    size = 7, face = "bold", col = "black", digits = 3, ...) {
  x <- eval_data_col(data, mapping$x)
  y <- eval_data_col(data, mapping$y)
  
  # correlation test
  test <- cor.test(x, y, method = method)
  r <- round(test$estimate, digits)
  
  # Only show if p < 0.05
  label <- if (test$p.value < 0.05) paste0(r) else ""
  
  ggplot(data = data, mapping = mapping) +
    annotate("text", x = 0.5, y = 0.5, label = label,
             size = size, fontface = face, color = col,
             hjust = 0.5, vjust = 0.5) +
    theme_void()
}

## 6.1.- Aa Hue Cold ####

aa_hue_cold_corr <- ggpairs(aa_hue_cold, 
                        title = "(a)",
                        upper = list(continuous = cor_sig),
                        lower = list(continuous = my_fn)) +
  theme_classic() + 
  theme(plot.title = element_text(hjust = 0,  # 0 = left, 0.5 = center, 1 = righ
                                  size = 20),
        plot.tag = element_text(face = "bold"),
        strip.text.x = element_text(size = 15),
        strip.text.y = element_text(size = 15))

## 6.2.- Aa Nav Cold ####

aa_nav_cold_corr <- ggpairs(aa_nav_cold, 
                            title = "(b)",
                            upper = list(continuous = cor_sig),
                            lower = list(continuous = my_fn)) +
  theme_classic() + 
  theme(plot.title = element_text(hjust = 0,  # 0 = left, 0.5 = center, 1 = righ
                                  size = 20),
        plot.tag = element_text(face = "bold"),
        strip.text.x = element_text(size = 15),
        strip.text.y = element_text(size = 15))

## 6.3.- Ps Nav Cold ####

ps_nav_cold_corr <- ggpairs(ps_nav_cold, 
                            title = "(c)",
                            upper = list(continuous = cor_sig),
                            lower = list(continuous = my_fn)) +
  theme_classic() + 
  theme(plot.title = element_text(hjust = 0,  # 0 = left, 0.5 = center, 1 = righ
                                  size = 20),
        plot.tag = element_text(face = "bold"),
        strip.text.x = element_text(size = 15),
        strip.text.y = element_text(size = 15))

## 6.4.- Ps Ter Cold ####

ps_ter_cold_corr <- ggpairs(ps_ter_cold, 
                            title = "(d)",
                            upper = list(continuous = cor_sig),
                            lower = list(continuous = my_fn)) +
  theme_classic() + 
  theme(plot.title = element_text(hjust = 0,  # 0 = left, 0.5 = center, 1 = righ
                                  size = 20),
        plot.tag = element_text(face = "bold"),
        strip.text.x = element_text(size = 15),
        strip.text.y = element_text(size = 15))

## 6.5.- Ps Gua Cold ####

ps_gua_cold_corr <- ggpairs(ps_gua_cold, 
                            title = "(e)",
                            upper = list(continuous = cor_sig),
                            lower = list(continuous = my_fn)) +
  theme_classic() + 
  theme(plot.title = element_text(hjust = 0,  # 0 = left, 0.5 = center, 1 = righ
                                  size = 20),
        plot.tag = element_text(face = "bold"),
        strip.text.x = element_text(size = 15),
        strip.text.y = element_text(size = 15))

## 6.6.- Ps Mad Cold ####

ps_mad_cold_corr <- ggpairs(ps_mad_cold, 
                            title = "(f)",
                            upper = list(continuous = cor_sig),
                            lower = list(continuous = my_fn)) +
  theme_classic() + 
  theme(plot.title = element_text(hjust = 0,  # 0 = left, 0.5 = center, 1 = righ
                                  size = 20),
        plot.tag = element_text(face = "bold"),
        strip.text.x = element_text(size = 15),
        strip.text.y = element_text(size = 15))

## 6.7.- Pp Mad Cold Pp ####

pp_cold_corr <- ggpairs(pp_cold, 
                        title = "(g)",
                        upper = list(continuous = cor_sig),
                        lower = list(continuous = my_fn)) +
  theme_classic() + 
  theme(plot.title = element_text(hjust = 0,  # 0 = left, 0.5 = center, 1 = righ
                                  size = 20),
        plot.tag = element_text(face = "bold"),
        strip.text.x = element_text(size = 15),
        strip.text.y = element_text(size = 15))

## 6.8.- Aa Hue Hot ####

my_fn <- function(data, mapping, method = "loess", span = 1.5, ...){
  p <- ggplot(data = data, mapping = mapping) + 
    geom_point(col = "#D71515", alpha = 0.5) + 
    geom_smooth(method = method, col = "black", span = span, ...)
  p
}

aa_hue_hot_corr <- ggpairs(aa_hue_hot, 
                            title = "   ",
                            upper = list(continuous = cor_sig),
                            lower = list(continuous = my_fn)) +
  theme_classic() + 
  theme(plot.title = element_text(hjust = 0,  # 0 = left, 0.5 = center, 1 = righ
                                  size = 20),
        plot.tag = element_text(face = "bold"),
        strip.text.x = element_text(size = 15),
        strip.text.y = element_text(size = 15))

## 6.9.- Aa Nav Hot ####

aa_nav_hot_corr <- ggpairs(aa_nav_hot, 
                            title = "   ",
                            upper = list(continuous = cor_sig),
                            lower = list(continuous = my_fn)) +
  theme_classic() + 
  theme(plot.title = element_text(hjust = 0,  # 0 = left, 0.5 = center, 1 = righ
                                  size = 20),
        plot.tag = element_text(face = "bold"),
        strip.text.x = element_text(size = 15),
        strip.text.y = element_text(size = 15))

## 6.10.- Ps Nav Hot ####

ps_nav_hot_corr <- ggpairs(ps_nav_hot, 
                            title = "   ",
                            upper = list(continuous = cor_sig),
                            lower = list(continuous = my_fn)) +
  theme_classic() + 
  theme(plot.title = element_text(hjust = 0,  # 0 = left, 0.5 = center, 1 = righ
                                  size = 20),
        plot.tag = element_text(face = "bold"),
        strip.text.x = element_text(size = 15),
        strip.text.y = element_text(size = 15))

## 6.11.- Ps Ter Hot ####

ps_ter_hot_corr <- ggpairs(ps_ter_hot, 
                            title = "   ",
                            upper = list(continuous = cor_sig),
                            lower = list(continuous = my_fn)) +
  theme_classic() + 
  theme(plot.title = element_text(hjust = 0,  # 0 = left, 0.5 = center, 1 = righ
                                  size = 20),
        plot.tag = element_text(face = "bold"),
        strip.text.x = element_text(size = 15),
        strip.text.y = element_text(size = 15))

## 6.12.- Ps Gua Hot ####

ps_gua_hot_corr <- ggpairs(ps_gua_hot, 
                            title = "   ",
                            upper = list(continuous = cor_sig),
                            lower = list(continuous = my_fn)) +
  theme_classic() + 
  theme(plot.title = element_text(hjust = 0,  # 0 = left, 0.5 = center, 1 = righ
                                  size = 20),
        plot.tag = element_text(face = "bold"),
        strip.text.x = element_text(size = 15),
        strip.text.y = element_text(size = 15))

## 6.13.- Ps Mad Hot ####

ps_mad_hot_corr <- ggpairs(ps_mad_hot, 
                            title = "   ",
                            upper = list(continuous = cor_sig),
                            lower = list(continuous = my_fn)) +
  theme_classic() + 
  theme(plot.title = element_text(hjust = 0,  # 0 = left, 0.5 = center, 1 = righ
                                  size = 20),
        plot.tag = element_text(face = "bold"),
        strip.text.x = element_text(size = 15),
        strip.text.y = element_text(size = 15))

## 6.14.- Pp Mad Cold Pp ####

pp_hot_corr <- ggpairs(pp_hot, 
                        title = "   ",
                        upper = list(continuous = cor_sig),
                        lower = list(continuous = my_fn)) +
  theme_classic() + 
  theme(plot.title = element_text(hjust = 0,  # 0 = left, 0.5 = center, 1 = righ
                                  size = 20),
        plot.tag = element_text(face = "bold"),
        strip.text.x = element_text(size = 15),
        strip.text.y = element_text(size = 15))

# 7.- Plotting ####

aa_hue_cold_wrap <- wrap_elements(ggmatrix_gtable(aa_hue_cold_corr))
aa_hue_hot_wrap <- wrap_elements(ggmatrix_gtable(aa_hue_hot_corr))
aa_nav_cold_wrap <- wrap_elements(ggmatrix_gtable(aa_nav_cold_corr))
aa_nav_hot_wrap <- wrap_elements(ggmatrix_gtable(aa_nav_hot_corr))

ps_nav_cold_wrap <- wrap_elements(ggmatrix_gtable(ps_nav_cold_corr))
ps_nav_hot_wrap <- wrap_elements(ggmatrix_gtable(ps_nav_hot_corr))
ps_ter_cold_wrap <- wrap_elements(ggmatrix_gtable(ps_ter_cold_corr))
ps_ter_hot_wrap <- wrap_elements(ggmatrix_gtable(ps_ter_hot_corr))
ps_gua_cold_wrap <- wrap_elements(ggmatrix_gtable(ps_gua_cold_corr))
ps_gua_hot_wrap <- wrap_elements(ggmatrix_gtable(ps_gua_hot_corr))
ps_mad_cold_wrap <- wrap_elements(ggmatrix_gtable(ps_mad_cold_corr))
ps_mad_hot_wrap <- wrap_elements(ggmatrix_gtable(ps_mad_hot_corr))

pp_cold_wrap <- wrap_elements(ggmatrix_gtable(pp_cold_corr))
pp_hot_wrap <- wrap_elements(ggmatrix_gtable(pp_hot_corr))

# Combine correlograms using patchwork

tiff("04_figures/99_98_Correlos_pairs_spot.tiff",
     units = "mm", width = 825, height = 825,
     res = 500, compression = "lzw")
aa_hue_cold_wrap + aa_hue_hot_wrap + ps_gua_cold_wrap + ps_gua_hot_wrap + 
  aa_nav_cold_wrap + aa_nav_hot_wrap + ps_mad_cold_wrap + ps_mad_hot_wrap + 
  ps_nav_cold_wrap + ps_nav_hot_wrap + pp_cold_wrap + pp_hot_wrap + 
  ps_ter_cold_wrap + ps_ter_hot_wrap + plot_layout(ncol = 4)
dev.off()

