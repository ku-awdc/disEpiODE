# library("disEpiODE")
devtools::load_all()
library("tidyverse")
library("sf")
library("pbapply")

# Check impact of farm size

kernels <- list(
  inverse = create_kernel("inverse", sigma = 100),
  exponential = create_kernel("exponential", sigma = 12.616),
  halfnormal = create_kernel("half-normal", sigma = 0.08456)
)
kernel <- kernels[["halfnormal"]]

landscape <- create_landscape(scale = 1.0)

all_farms <- list(
  vsmall_close = create_farm_placement(landscape, buffer_radius = 0.05, buffer_offset_percent = 0.3),
  vsmall_reg = create_farm_placement(landscape, buffer_radius = 0.05, buffer_offset_percent = 0.2),
  vsmall_far = create_farm_placement(landscape, buffer_radius = 0.05, buffer_offset_percent = 0.1),
  small_close = create_farm_placement(landscape, buffer_radius = 0.1, buffer_offset_percent = 0.3),
  small_reg = create_farm_placement(landscape, buffer_radius = 0.1, buffer_offset_percent = 0.2),
  regular_close = create_farm_placement(landscape, buffer_radius = 0.15, buffer_offset_percent = 0.25),
  regular_reg = create_farm_placement(landscape, buffer_radius = 0.15, buffer_offset_percent = 0.2),
  large_reg = create_farm_placement(landscape, buffer_radius = 0.2, buffer_offset_percent = 0.2)
)


names(all_farms) |>
  map_df(\(x) all_farms[[x]] |> mutate(Type = x)) |>
  ggplot() +
  geom_sf(aes(fill = label)) +
  facet_wrap(~Type)

enframe(all_farms, name = "Type") %>%
  unnest(value) %>%
  glimpse() %>%
  st_sf(sf_column_name = "buffer_polygon") %>%
  ggplot() +
  geom_sf(data = landscape, fill = NA, linetype = "dashed") +
  geom_sf(aes(fill = label)) +
  geom_sf_text(
    color = "black",
    aes(geometry = buffer_point, label = scales::percent(buffer_area, suffix = ""))) +
  
  facet_wrap(~Type, nrow = 2, shrink = TRUE, axis.labels = "all") +
  coord_sf(expand = FALSE, clip = FALSE) +
  labs(fill = NULL) +
  ggpubr::labs_pubr(15) +
  ggpubr::theme_pubr(15) +
  theme(
    axis.text = element_blank(),
    axis.ticks = element_blank(),
    axis.line = element_blank(),
    axis.title = element_blank(),
    legend.direction = "horizontal",
    legend.margin = ggplot2::margin(),
  ) +
  theme(legend.position = "bottom") +
  NULL

expand_grid(PatchSize = 10^seq(0, -3, by = -0.01), GridType = c("hexagon", "square", "triangle"), Rotate = 0) %>%
  rowwise() %>%
  group_split() %>%
  pblapply(function(x) {
    ss <- try(grid <- create_grid(landscape, patch_area = x$PatchSize, grid_type = x$GridType, rotate = x$Rotate))
    if (inherits(ss, "try-error")) {
      return(NULL)
    }

    lapply(names(all_farms), function(f) {
      overlap <- create_farm_overlap(grid, all_farms[[f]])
      init <- create_initial_state(grid, overlap, start_prev = 0.5)
      beta_matrix <- create_transmission_matrix(grid, kernel, beta_baseline = 0.05)
      taufun <- create_si_model(grid, beta_matrix, init, overlap, root = "B")
      tau <- taufun(prevalence = 0.5)
      bind_cols(x, tau) %>% mutate(FarmType = f, Kernel = "half-normal")
    }) %>%
      bind_rows()
  }) %>%
  bind_rows() ->
results

results |>
  filter(Area == "Population") |>
  ggplot(aes(x = PatchSize, y = Time, col = FarmType)) +
  geom_line() +
  scale_x_log10_rev() +
  facet_wrap(~GridType, ncol = 1) +
  theme_light()

# ggsave("087_farmsize_results.pdf", height=8, width=10)
# save(results, all_farms, file="087_farmsize_results.rds")


# results <- readRDS("notebooks/087_farmsize_results.rds")
results
results |>
  mutate(
    Kernel = Kernel %>% fct_inorder(),
    Area = fct_inorder(Area),
    GridType = fct(GridType, c("triangle", "square", "hexagon"))
  ) %>%
  filter(Area == "Population") |>
  ggplot(aes(x = PatchSize, y = Time, col = FarmType)) +
  geom_line() +
  scale_x_log10_rev() +
  theme_reverse_arrow_x() +
  # facet_wrap(~GridType, ncol=1) +
  facet_grid(GridType ~ .) +
  # scale_colour_discrete() +
  scale_color_brewer(type = "div") +

  # scale_color_viridis_d(option = "viridis", end = .8, direction = -1) +
  guides(color = guide_legend(override.aes = list(fill = NA, linewidth = 1.5))) +
  expand_limits(y = 0) +
  labs(color = NULL) +
  labs(x = "Patch Size") +
  ggpubr::labs_pubr(15) +
  ggpubr::theme_pubr(15) +
  theme(legend.position = "bottom") +
  NULL

# ggsave("087_farmsize_results.pdf", height=8, width=10)
# save(results, all_farms, file="087_farmsize_results.rds")
