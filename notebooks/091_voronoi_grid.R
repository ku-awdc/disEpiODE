# library("disEpiODE")
devtools::load_all()
library("tidyverse")
library("sf")
library("pbapply")

# Check impact of rotation (and farm size?)

## TODO: some triangle size/rotations create an invalid grid - move function to hexscape and make the fancy segmentation of edge triangles optional (and only for rotation==0)

landscape <- create_landscape(scale = 1.0)
farms <- create_farm_placement(landscape)

kernels <- list(
  inverse = create_kernel("inverse", sigma = 100),
  exponential = create_kernel("exponential", sigma = 12.616),
  halfnormal = create_kernel("half-normal", sigma = 0.08456)
)
# kernels <- kernels["halfnormal"]

seq_voronoi_grids <- seq_voronoi(landscape, n = 3000)

seq_voronoi_grids <- seq_voronoi_grids %>%
  map(\(voronoi) {
    voronoi %>%
      st_sf(sf_column_name = "geometry") %>%
      rowid_to_column("ID") %>%
      mutate(area = st_area(geometry)) %>%
      identity()
  })

# seq_voronoi_grids[[4]]
# create_grid(landscape, n = 4)

expand_grid(
  grid = seq_voronoi_grids
) %>%
  rowwise() %>%
  group_split() %>%
  pblapply(function(x) {
    # browser()
    grid <- x$grid[[1]]
    x$PatchSizeMin <- min(grid$area)
    x$PatchSizeMean <- mean(grid$area)
    x$PatchSizeMax <- max(grid$area)
    x$PatchSize <- median(grid$area)
    overlap <- create_farm_overlap(grid, farms)
    init <- create_initial_state(grid, overlap, start_prev = 0.5)

    lapply(names(kernels), function(k) {
      beta_matrix <- create_transmission_matrix(grid, kernels[[k]], beta_baseline = 0.05)
      taufun <- create_si_model(grid, beta_matrix, init, overlap, root = "B")
      tau <- taufun(prevalence = 0.5)
      bind_cols(x, tau, Kernel = k)
    }) %>%
      bind_rows()
  }) %>%
  bind_rows() ->
results

results |>
  # mutate(Kernel = "halfnormal") %>%
  glimpse() %>%
  mutate(
    Kernel = Kernel %>% fct_inorder(),
  ) %>%
  # mutate(Rotate_label = expression(Rotate ~ degree)) %>%
  filter(Area == "Population") |>
  ggplot(aes(x = PatchSize, y = Time, col = Kernel)) +
  geom_line() +
  scale_x_log10_rev() +
  theme_reverse_arrow_x() +
  # facet_grid(Kernel~.) +
  scale_color_viridis_d(option = "viridis", end = .8, direction = -1) +
  guides(color = guide_legend(override.aes = list(fill = NA, linewidth = 1.5))) +
  expand_limits(y = 0) +
  labs(color = NULL) +
  labs(x = "Patch Size") +
  ggpubr::labs_pubr(15) +
  ggpubr::theme_pubr(15) +
  theme(
    strip.placement = "outside",
    # axis.text = element_blank(),
    # axis.ticks = element_blank(),
    # axis.line = element_blank(),
    # axis.title = element_blank(),
    legend.direction = "horizontal",
    legend.margin = ggplot2::margin(),
    plot.margin = ggplot2::unit(1 + c(0, 0, 0, 0), "pt")
  ) +
  theme(legend.position = "bottom") +
  NULL

saveRDS(results, "091_voronoi_sequence_results.rds")

ggsave(
  filename = "figures/091_voronoi_tau_plot.svg",
  device = svglite::svglite,
  width = 13,
  height = 8
)
