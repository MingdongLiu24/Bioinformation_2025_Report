###########################################
# Title: Final Report Code
# Author: Mingdong Liu
# Date: 12/16/2025
###########################################

library(R.matlab)
library(tidyverse)
library(ggplot2)

# Read the MAT file
data <- readMat("loc_backup.mat")
sobj <- data$sobj

# ---------- Mapping ----------
loc_x       <- as.numeric(sobj[[1]])
loc_y       <- as.numeric(sobj[[2]])
loc_z       <- as.numeric(sobj[[3]])     
loc_t       <- as.numeric(sobj[[4]])     
loc_photons <- as.numeric(sobj[[5]])
loc_bg      <- as.numeric(sobj[[6]])
loc_ll      <- as.numeric(sobj[[7]])
loc_crlb    <- sobj[[8]]
loc_step    <- as.numeric(sobj[[9]])     

###################
# ---- Step-1 -----
###################

df_xy <- tibble(x = loc_x, y = loc_y)

p1 <- ggplot(df_xy, aes(x, y)) +
  stat_bin2d(bins = 80) +
  scale_fill_gradient(low = "black", high = "red") +
  coord_fixed() +
  labs(x = "X position", y = "Y position") +
  theme_classic(base_size = 14)

plot(p1)

ggsave("cell_density_heatmap.png", p1, width = 6, height = 5)


###################
# ---- Step-2 -----
###################


CRLB_x <- loc_crlb[,1]
CRLB_y <- loc_crlb[,2]

psize_nm <- 119
prec_x_nm <- sqrt(CRLB_x) * psize_nm
prec_y_nm <- sqrt(CRLB_y) * psize_nm
prec_xy_nm <- sqrt(prec_x_nm^2 + prec_y_nm^2)

p2 <- ggplot(tibble(prec = prec_xy_nm), aes(prec)) +
  geom_histogram(bins = 70, fill = "#3B82F6", color = NA) +
  labs(x = "Localization Precision (nm)", y = "Count",
) +
  theme_classic(base_size = 14)

plot(p2)

ggsave("precision_histogram.png", p2, width = 6, height = 5)


###################
# ---- Step-3 -----
###################

df2 <- tibble(
  x = loc_x,
  y = loc_y,
  prec = prec_xy_nm
)

numBins <- 60

pmap <- df2 %>%
  mutate(
    xbin = cut(x, breaks = numBins),
    ybin = cut(y, breaks = numBins)
  ) %>%
  group_by(xbin, ybin) %>%
  summarise(mean_prec = mean(prec), .groups = "drop") %>%
  mutate(mean_prec_scaled = mean_prec * 1000)


p3 <- ggplot(pmap, aes(xbin, ybin, fill = mean_prec_scaled)) +
  geom_tile() +
  scale_fill_viridis_c(option = "turbo", limits = c(1000, 3000)) +
  coord_fixed() +
  labs(title = "Spatial Localization Precision Map (C1000)",
       x = "X position", y = "Y position",
       fill = "Precision C1000 (a.u.)") +
  theme_classic(base_size = 14)

plot(p3)

###################
# ---- Step-4 -----
###################

df_corr <- tibble(
  photons = loc_photons,
  bg = loc_bg,
  ll = loc_ll,
  prec = prec_xy_nm
)

p4 <- ggplot(df_corr, aes(photons, prec)) +
  geom_point(alpha = 0.3, size = 1) +s
  labs(x = "Photon Count", y = "Localization Precision (nm)",
       title = "Precision vs Photons") +
  theme_classic(base_size = 14)

plot(p4)

ggsave("precision_vs_photon.png", p4, width = 6, height = 5)

p5 <- ggplot(df_corr, aes(bg, prec)) +
  geom_point(alpha = 0.3, size = 1) +
  labs(x = "Background (a.u.)", y = "Localization Precision (nm)",
       title = "Precision vs Background") +
  theme_classic(base_size = 14)

plot(p5)

ggsave("precision_vs_background.png", p5, width = 6, height = 5)