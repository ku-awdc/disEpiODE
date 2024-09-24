devtools::load_all()
library(tidyverse)

landscape <- create_landscape(1)

p_basic <- ggplot() +
  geom_sf(data = landscape, fill = NA) +
  coord_sf(expand = FALSE) +
  scale_x_continuous(breaks = c(0, 1), sec.axis = dup_axis()) +
  scale_y_continuous(breaks = c(0, 1), sec.axis = dup_axis()) +
  ggpubr::labs_pubr(15) +
  ggpubr::theme_pubr(15) +
  theme(
    axis.line = element_blank(),
    axis.ticks = element_blank(),
    # plot.margin = margin(t = 20, "pt")
  ) +
  NULL
border <- 0.01
pois_points <- pracma::poisson2disk(
  n = 100, a = 1 - border, b = 1 - border,
  info = TRUE
)

pois_points %>%
  dist() %>%
  min()

#' Reorder points such that it is their proximity to the center...


all_points <- pois_points %>%
  st_multipoint(dim = 2) %>%
  st_sfc() %>%
  st_cast("POINT") %>%
  identity()

p_basic +
  geom_sf(data = all_points)

st_voronoi(
  all_points %>% st_union(),
  envelope = landscape
) %>%
  st_collection_extract() %>%
  st_intersection(
    landscape
  ) -> full_voronoi

p_basic +
  geom_sf(data = full_voronoi, fill = NA)

voronoi_ordering <- st_intersects(all_points, full_voronoi, sparse = TRUE)
# voronoi_ordering %>% lengths()
# voronoi_ordering %>% flatten_int()
full_voronoi <- full_voronoi[voronoi_ordering %>% flatten_int(), ]
full_voronoi
# st_intersects(all_points, full_voronoi, sparse = TRUE)

#' @returns Does not return the surfaces ordered correctly.
create_voronoi <- function(all_points, landscape) {
  unordered_voronoi <- st_voronoi(
    all_points %>% st_union(),
    envelope = landscape
  ) %>%
    st_collection_extract(type = "POLYGON")

  voronoi_ordering <- st_intersects(all_points, unordered_voronoi, sparse = TRUE)
  ordered_voronoi <- unordered_voronoi[unlist(voronoi_ordering, recursive = FALSE), ]

  st_intersection(ordered_voronoi, landscape)
}

p_basic +
  geom_sf(aes(color = "5"), data = create_voronoi(all_points[1:5, ], landscape), fill = NA) +
  geom_sf(aes(color = "25"), data = create_voronoi(all_points[1:25, ], landscape), fill = NA) +
  geom_sf(aes(color = "full"), data = create_voronoi(all_points, landscape), fill = NA) +
  labs(color = NULL) +
  # guides(color = guide_legend(override.aes = list(fill = color))) +
  NULL

all_points[
  all_points %>%
    st_distance(y = st_point(c(0.5, 0.5))) %>%
    order(),
] -> all_points

seq_voronoi <- function(all_points, landscape) {
  #' sort such that they are ordered by closeness to landscape centroid
  all_points[
    all_points %>%
      st_distance(y = st_point(c(0.5, 0.5))) %>%
      order(),
  ]


  remaining_points <- seq_len(length(all_points))
  used_points <- integer()

  #' First voronoi uses three points
  all_voronoi <- list(
    create_voronoi(all_points = all_points[1:3, ], landscape)
  )
  remaining_points <- remaining_points[-c(1:3)]
  used_points <- c(used_points, 1:3)

  current_voronoi <- all_voronoi[[1]]
  # browser()
  repeat {
    if (length(remaining_points) == 0) {
      break
    }

    next_point_id <- sample.int(
      length(remaining_points),
      size = 1, replace = FALSE,
      prob = {
        st_area(current_voronoi)[
          st_intersects(all_points[remaining_points, ], current_voronoi) %>% flatten_int()
        ]
      }
    )
    next_point <- remaining_points[next_point_id]
    used_points <- append(used_points, next_point)
    remaining_points <- remaining_points[-next_point_id]

    current_voronoi <- create_voronoi(all_points = all_points[used_points, ], landscape)
    all_voronoi[[length(all_voronoi) + 1]] <- current_voronoi
  }

  all_voronoi
}

# seq_voronoi(all_points = all_points, landscape)

p_basic +
  geom_sf(aes(color = "5"), data = create_voronoi(all_points[1:2, ], landscape), fill = NA) +
  # geom_sf(aes(color = "25"), data = create_voronoi(all_points[1:25, ], landscape), fill = NA) +
  # geom_sf(aes(color = "full"), data = create_voronoi(all_points, landscape), fill = NA) +
  labs(color = NULL) +
  # guides(color = guide_legend(override.aes = list(fill = color))) +
  NULL


all_seq_voronoi <- seq_voronoi(all_points = all_points, landscape)

all_seq_voronoi %>% lengths()


# all_seq_voronoi %>% lengths()
# all_seq_voronoi %>% map_dbl(nrow)
# all_seq_voronoi[[1]] -> A
# list(A) -> aaa
# aaa[[length(aaa) + 1]] <- A
# aaa
# all_seq_voronoi[[2]]

p_basic +
  geom_sf(data = all_seq_voronoi[[1]], fill = NA) +
  geom_sf(data = all_seq_voronoi[[2]], fill = NA) +

  NULL

p_basic +
  all_seq_voronoi %>%
  # head() %>%
  imap(\(voronoi, idx) {
    geom_sf(data = voronoi, aes(color = idx), fill = NA, show.legend = FALSE)
  }) +
  scale_color_viridis_c(direction = -1) +
  NULL

p_basic +
  geom_sf(data = all_seq_voronoi[[length(all_seq_voronoi)]], fill = NA) +
  geom_sf(data = full_voronoi, fill = NA) +
  NULL

# VALIDATION
# all_seq_voronoi %>%
#   map_dbl(
#     \(voronoi) min(st_area(voronoi))
#   ) %>%
#   plot()

# all_seq_voronoi %>%
#   map_dbl(
#     \(voronoi) mean(st_area(voronoi))
#   ) %>%
#   plot()

# all_seq_voronoi %>%
#   map_dbl(
#     \(voronoi) median(st_area(voronoi))
#   ) %>%
#   plot()
