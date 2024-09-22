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

expand_grid(PatchSize = 10^seq(0, -3, by = -0.01), GridType = c("hexagon", "square", "triangle"), Rotate = c(0, 22, 45)) %>%
  rowwise() %>%
  group_split() %>%
  pblapply(function(x) {
    ss <- try(grid <- create_grid(landscape, patch_area = x$PatchSize, grid_type = x$GridType, rotate = x$Rotate))
    if (inherits(ss, "try-error")) {
      return(NULL)
    }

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
    Area = fct_inorder(Area),
    GridType = fct(GridType, c("triangle", "square", "hexagon"))
  ) %>%
  mutate(Rotate_label = str_c(Rotate, "\u00B0")) %>% 
  # mutate(Rotate_label = expression(Rotate ~ degree)) %>% 
  filter(Area == "Population") |>
  ggplot(aes(x = PatchSize, y = Time, col = Rotate_label)) +
  geom_line() +
  scale_x_log10_rev() +
  theme_reverse_arrow_x() +
  facet_grid(GridType ~ Kernel) +
  scale_color_viridis_d(option = "viridis", end = .8, direction = -1) + 
  guides(color = guide_legend(override.aes = list(fill = NA, linewidth = 1.5))) +
  expand_limits(y = 0) +
  labs(color = NULL) +
  labs(x = "Patch Size") +
  ggpubr::labs_pubr(15) +
  ggpubr::theme_pubr(15) +
  theme(legend.position = "bottom") +
  NULL

# ggsave("086_rotation_results.pdf", height = 8, width = 10)
# saveRDS(results, "086_rotation_results.rds")

# Other kernels don't matter
# readRDS("086_rotation_results.rds") -> results
# results %>% count(Kernel)

# results |>
#   mutate(Kernel = "halfnormal") %>%
#   glimpse() %>%
#   mutate(
#     Kernel = Kernel %>% fct_inorder(),
#     Area = fct_inorder(Area),
#     GridType = fct(GridType, c("triangle", "square", "hexagon"))
#   ) %>%
#   mutate(Rotate_label = str_c(Rotate, "\u00B0")) %>% 
#   # mutate(Rotate_label = expression(Rotate ~ degree)) %>% 
#   filter(Area == "Population") |>
#   ggplot(aes(x = PatchSize, y = Time, col = Rotate_label)) +
#   geom_line() +
#   scale_x_log10_rev() +
#   theme_reverse_arrow_x() +
#   facet_grid(GridType ~ .) +
#   scale_color_viridis_d(option = "viridis", end = .8, direction = -1) + 
#   guides(color = guide_legend(override.aes = list(fill = NA, linewidth = 1.5))) +
#   expand_limits(y = 0) +
#   labs(color = NULL) +
#   labs(x = "Patch Size") +
#   ggpubr::labs_pubr(15) +
#   ggpubr::theme_pubr(15) +
#   theme(legend.position = "bottom") +
#   NULL
