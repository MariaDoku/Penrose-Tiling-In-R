
library(ggplot2)

phi <- (1 + sqrt(5)) / 2

n <- 9
angles <- seq(0, 2 * pi, length.out = 10)[-10]

triangles <- data.frame()

for (i in seq_len(n)) {

  radius <- i / n

  for (j in seq_along(angles)) {

    a1 <- angles[j]
    a2 <- angles[j] + 2 * pi / 5

    triangles <- rbind(
      triangles,
      data.frame(
        x = c(0, radius * cos(a1), radius * cos(a2)),
        y = c(0, radius * sin(a1), radius * sin(a2)),
        group = paste(i, j, sep = "_")
      )
    )
  }
}

p <- ggplot(
  triangles,
  aes(x = x, y = y, group = group)
) +
  geom_polygon(
    fill = "white",
    color = "black",
    linewidth = 0.35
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

print(p)

dir.create("output", showWarnings = FALSE)

ggsave(
  "output/penrose_study_01.png",
  plot = p,
  width = 8,
  height = 8,
  dpi = 300,
  bg = "white"
)
