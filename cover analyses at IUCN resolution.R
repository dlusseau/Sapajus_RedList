#####################################################################################################
###################################################################################################
#####################################################################################################
###################################################################################################
#analyse
#let's do the whole stack at once
install.packages("landscapemetrics")
library("landscapemetrics")
library(terra)
library(sf)

library(dplyr)
library(tidyr)
library(ggplot2)
library(stringr)




tcd_2km_stack<-rast("data/canopy_pct_2km_2000_2025.tif")

rcl50 <- matrix(c(
  0,  33, 0,
  33, 100, 1
), ncol = 3, byrow = TRUE)

rcl60 <- matrix(c(
  0,  40, 0,
  40, 100, 1
), ncol = 3, byrow = TRUE)

rcl70 <- matrix(c(
  0,  47, 0,
  47, 100, 1
), ncol = 3, byrow = TRUE)

rcl80 <- matrix(c(
  0,  56, 0,
  56, 100, 1
), ncol = 3, byrow = TRUE)

rcl90 <- matrix(c(
  0,  70, 0,
  70, 100, 1
), ncol = 3, byrow = TRUE)



forest_50 <- terra::classify(
  tcd_2km_stack,
  rcl = rcl50,
  include.lowest = TRUE,  # include 0
  right = FALSE           # intervals are [from, to)
)

forest_60 <- terra::classify(
  tcd_2km_stack,
  rcl = rcl60,
  include.lowest = TRUE,  # include 0
  right = FALSE           # intervals are [from, to)
)

forest_70 <- terra::classify(
  tcd_2km_stack,
  rcl = rcl70,
  include.lowest = TRUE,  # include 0
  right = FALSE           # intervals are [from, to)
)

forest_80 <- terra::classify(
  tcd_2km_stack,
  rcl = rcl80,
  include.lowest = TRUE,  # include 0
  right = FALSE           # intervals are [from, to)
)

forest_90 <- terra::classify(
  tcd_2km_stack,
  rcl = rcl90,
  include.lowest = TRUE,  # include 0
  right = FALSE           # intervals are [from, to)
)



df2plot <- terra::as.data.frame(tcd_2km_stack, xy = TRUE, na.rm = TRUE)

df_long <- df2plot %>%
  pivot_longer(
    cols = -c(x, y),
    names_to = "layer",
    values_to = "tcd"
  ) %>%
  mutate(
    year = str_extract(layer, "\\d{4}") %>% as.integer(),
    year = factor(year, levels = sort(unique(year)))
  )


pal_opt <- getOption("terra.pal")
pal <- if (is.function(pal_opt)) {
  pal_opt(256)
} else if (is.character(pal_opt) && length(pal_opt) > 1) {
  pal_opt
} else {
  terra::map.pal("viridis", 256)  # terra default palette [1](https://rspatial.github.io/terra/reference/plot.html)[2](https://rspatial.github.io/terra/reference/mappal.html)
}


lims <- range(df_long$tcd, na.rm = TRUE)

p <- ggplot(df_long, aes(x, y, fill = tcd)) +
  geom_raster() +
  coord_equal(expand = FALSE) +
  facet_wrap(~year, ncol = 8) +
  
  scale_fill_gradientn(
    colours = pal,
    limits  = lims,
    name    = "Canopy (%)",
    oob     = scales::squish
  ) +
  
  theme_minimal(base_size = 7) +
  theme(
    panel.grid = element_blank(),
    axis.title = element_blank(),
    axis.text = element_blank(),
    axis.ticks = element_blank(),
    strip.text = element_text(size = 7, margin = margin(1, 1, 1, 1)),
    legend.position = "bottom",
    legend.key.width = unit(18, "mm"),
    legend.key.height = unit(3, "mm"),
    legend.title = element_text(size = 7),
    legend.text = element_text(size = 6),
    plot.margin = margin(4, 4, 4, 4)
  )

ggsave(p,file="results/annual change in forest cover 2km res.png",width=50,height=30,units="cm",res=200,device=png)



install.packages(c("gganimate", "gifski"))
library(gganimate)



p_gif <- ggplot(df_long, aes(x, y, fill = tcd)) +
  geom_raster() +
  coord_equal(expand = FALSE) +
  scale_fill_gradientn(
    colours = pal,
    limits  = lims,
    name    = "Canopy (%)",
    oob     = scales::squish
  ) +
  labs(
    title = "Canopy cover (%) — {current_frame}",
    subtitle = "Paraguayan range of Sapajus cay, 2×2 km grid",
    x = NULL, y = NULL
  ) +
  theme_minimal(base_size = 11) +
  theme(
    panel.grid = element_blank(),
    axis.text = element_blank(),
    axis.ticks = element_blank(),
    legend.position = "bottom"
  ) +
  transition_manual(year)   # one frame per year (discrete) [3](https://www.quantargo.com/help/r/latest/packages/gganimate/1.0.7/transition_manual)[1](https://gganimate.com/)


anim <- animate(
  p_gif,
  fps = 5,
  nframes = length(levels(df_long$year)) * 5,  # ~5 frames per year
  width = 800, height = 1200,
  renderer = gifski_renderer(loop = TRUE)
)
anim_save("results/canopy_2000_2025_slow.gif", anim)




forest_stacks <- list(
  `50` = forest_50,
  `60` = forest_60,
  `70` = forest_70,
  `80` = forest_80,
  `90` = forest_90
)


layer_years <- function(x, years = 2000:2025) {
  nm <- names(x)
  if (!is.null(nm) && all(grepl("\\d{4}", nm))) {
    as.integer(str_extract(nm, "\\d{4}"))
  } else {
    # fallback: assume ordering corresponds to years vector
    years[seq_len(nlyr(x))]
  }
}



forest_counts_df <- bind_rows(lapply(names(forest_stacks), function(th) {
  x <- forest_stacks[[th]]
  s <- terra::global(x, fun = "sum", na.rm = TRUE)
  
  tibble(
    threshold = as.integer(th),
    year      = layer_years(x),
    n_cells_forest = as.numeric(s[["sum"]])*4 # 2x2 km resolution going to km2
  )
}))

forest_counts_df

forest_counts_df$threshold<-factor(forest_counts_df$threshold)
forest_counts_df$year<-factor(forest_counts_df$year)


library(scales)

lossplot<-ggplot(forest_counts_df,aes(x = year, y = n_cells_forest, color = threshold, group = threshold)) +
  geom_line(linewidth = 1.05, alpha = 0.9) +
  geom_point(size = 1.5, alpha = 0.9) +
  scale_color_viridis_d(option = "D", end = 0.92, name = "Probability of Hooded capuchin presence") +
  scale_x_discrete(breaks = as.character(seq(2000, 2025, by = 5)))+  
  scale_y_continuous(labels = comma) +
  labs(
    title = "Forest cover by canopy cover threshold over time",
    x = NULL,
    y = "Forest area (km2)"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    panel.grid.minor = element_blank(),
    legend.position = "bottom",
    legend.title = element_text(size = 11),
    legend.text  = element_text(size = 10),
    plot.title   = element_text(face = "bold"),
    plot.subtitle = element_text(color = "grey30")
  )



ggsave(lossplot,file="results/trends in forest cover.png",width=20,height=15,units="cm",res=200,device=png)




what_metrics <- c(
  "lsm_c_np",
  "lsm_c_area_mn",
  "lsm_c_area_sd",
  "lsm_c_cohesion",
  "lsm_c_contig_mn",
  "lsm_c_enn_mn",
  "lsm_c_enn_sd",
  "lsm_l_contag"
)

target_class <- 1 

calc_one_layer_tbl <- function(r) {
  res <- landscapemetrics::calculate_lsm(
    r,
    what = what_metrics,
    directions = 8,
    verbose = FALSE
  ) 
  
  
  res <- res %>%
    dplyr::filter((.data$level == "class" & .data$class == target_class) |
                    (.data$level == "landscape"))
  
  # Wide row: one column per metric name
  wide <- res %>%
    dplyr::select(.data$metric, .data$value) %>%
    dplyr::distinct() %>%
    tidyr::pivot_wider(names_from = metric, values_from = value)
  
  # Standardize names to your preferred dataframe column names
  wide %>%
    dplyr::rename(
      np          = np,
      mean_area   = area_mn,
      sd_area     = area_sd,
      cohesion    = cohesion,
      contig_mean = contig_mn,
      NN_mean     = enn_mn,
      NN_sd       = enn_sd,
      contag      = contag
    )
}

years <- 2000:2025   


fragmentation_class <- purrr::imap_dfr(forest_stacks, function(stack, thr) {
  tibble(
    year = years,
    habitat = as.integer(thr),
    layer_index = seq_along(years)
  ) %>%
    dplyr::mutate(metrics = purrr::map(layer_index, ~ calc_one_layer_tbl(stack[[.x]]))) %>%
    tidyr::unnest_wider(metrics) %>%
    dplyr::select(-layer_index)
})

fragmentation_class


###first plot



df_plot <- fragmentation_class %>%
  dplyr::mutate(year = as.integer(year),
                habitat = factor(habitat)) %>%
  dplyr::select(year, habitat, np, mean_area, sd_area, cohesion) %>%
  tidyr::pivot_longer(
    cols = c(np, mean_area, sd_area, cohesion),
    names_to = "metric",
    values_to = "value"
  ) %>%
  dplyr::mutate(
    metric = factor(
      metric,
      levels = c("np", "mean_area", "sd_area", "cohesion"),
      labels = c("Number of patches", "Mean patch area", "SD patch area", "Cohesion")
    )
  )



p_frag <- ggplot(df_plot, aes(x = year, y = value, color = habitat, group = habitat)) +
  geom_line(linewidth = 1.05, alpha = 0.9) +
  geom_point(size = 1.4, alpha = 0.9) +
  facet_wrap(~ metric, ncol = 2, scales = "free_y") +
  scale_x_continuous(breaks = seq(2000, 2025, by = 5)) +
  scale_color_viridis_d(option = "D", end = 0.92, name = "Habitat (probability of capuchin presence)") +
  scale_y_continuous(labels = scales::label_comma()) +
  labs(
    x = NULL,
    y = NULL,
    title = "Fragmentation metrics over time by habitat threshold",
  ) +
  theme_minimal(base_size = 12) +
  theme(
    panel.grid.minor = element_blank(),
    strip.text = element_text(face = "bold"),
    legend.position = "bottom",
    plot.title = element_text(face = "bold")
  )

p_frag
ggsave(p_frag,file="results/fragmentation plot 1.png",width=22,height=25,units="cm",res=200,device=png)




df_plot2 <- fragmentation_class %>%
  dplyr::mutate(
    year = as.integer(year),
    # keep year as factor for discrete scale control
    year = factor(year, levels = 2000:2025),
    habitat = factor(habitat)
  ) %>%
  dplyr::select(year, habitat, contig_mean, NN_mean, NN_sd, contag) %>%
  tidyr::pivot_longer(
    cols = c(contig_mean, NN_mean, NN_sd, contag),
    names_to = "metric",
    values_to = "value"
  ) %>%
  dplyr::mutate(
    metric = factor(
      metric,
      levels = c("contig_mean", "NN_mean", "NN_sd", "contag"),
      labels = c("Mean contiguity", "Mean nearest-neighbour distance",
                 "SD nearest-neighbour distance", "Contagion index")
    )
  )

p_frag2 <- ggplot(df_plot2, aes(x = year, y = value, color = habitat, group = habitat)) +
  geom_line(linewidth = 1.05, alpha = 0.9) +
  geom_point(size = 1.4, alpha = 0.9) +
  facet_wrap(~ metric, ncol = 2, scales = "free_y") +
  scale_x_discrete(breaks = as.character(seq(2000, 2025, by = 5))) +
  scale_color_viridis_d(option = "D", end = 0.92, name = "Habitat (probability of capuchin presence)") +
  scale_y_continuous(labels = scales::label_comma()) +
  labs(
    x = NULL,
    y = NULL,
    title = "Fragmentation metrics over time by habitat threshold"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    panel.grid.minor = element_blank(),
    strip.text = element_text(face = "bold"),
    legend.position = "bottom",
    legend.title = element_text(size = 11),
    legend.text  = element_text(size = 10),
    plot.title   = element_text(face = "bold"),
    plot.subtitle = element_text(color = "grey30")
  )
p_frag2
ggsave(p_frag2,file="results/fragmentation plot 2.png",width=22,height=25,units="cm",res=200,device=png)


write.csv(fragmentation_class,file="results/fragmentation_df.csv")













