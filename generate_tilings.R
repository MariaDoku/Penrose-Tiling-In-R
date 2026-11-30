
library(ggplot2)
library(penrosetiling)

phi <- (1 + sqrt(5)) / 2

tiling <- return_starting_circle(
  point_x = 0,
  point_y = 0,
  rotation = 0,
  side_length = 10,
  shape = "T"
)

for (i in 1:5) {
  tiling <- substitution(tiling)
}

triangles <- do.call(
  rbind,
  lapply(seq_len(nrow(tiling)), function(i) {
    data.frame(
      x = c(
        tiling$point1_x[i],
        tiling$point2_x[i],
        tiling$point3_x[i]
      ),
      y = c(
        tiling$point1_y[i],
        tiling$point2_y[i],
        tiling$point3_y[i]
      ),
      group = i
    )
  })
)

p <- ggplot(
  triangles,
  aes(x = x, y = y, group = group)
) +
  geom_polygon(
    fill = "white",
    color = "black",
    linewidth = 0.25
  ) +
  coord_equal() +
  theme_void() +
  theme(
    plot.background = element_rect(
      fill = "white",
      color = NA
    ),
    panel.background = element_rect(
      fill = "white",
      color = NA
    )
  )

dir.create("output", showWarnings = FALSE)

ggsave(
  "output/penrose_study_01.png",
  plot = p,
  width = 10,
  height = 10,
  dpi = 300,
  bg = "white"
)

print(p)
