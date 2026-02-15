x = matrix(c(3,3,3,3,1,3,
             3,3,3,2,1,2,
             3,3,3,1,2,1,
             1,3,2,2,2,2,
             2,2,2,1,1,2,
             1,2,1,1,1,1),
            nrow = 6,
            byrow = TRUE)


library(ggplot2)
library(reshape2)  # 用于melt()

x = matrix(c(
  5, 5, 4, 4, 3, 3,
  5, 4, 4, 3, 3, 2,
  4, 4, 3, 3, 2, 2,
  3, 3, 3, 2, 2, 1,
  3, 2, 2, 2, 1, 1,
  2, 2, 1, 1, 1, 1
), nrow = 6, byrow = TRUE)

simx = matrix(c(
  5, 5, 5, 4, 3, 3,
  5, 2, 4, 4, 3, 4,  
  5, 4, 3, 1, 2, 3,  
  4, 1, 1, 2, 3, 2, 
  1, 1, 2, 2, 3, 2,
  1, 2, 2, 1, 2, 3   
), nrow = 6, byrow = TRUE) |> 
  terra::rast()
names(simx) = "simx"
terra::plot(simx)
df.x = terra::as.data.frame(simx ,xy = TRUE)


ggplot2::ggplot(df.x, ggplot2::aes(x = x, y = y, fill = factor(simx))) +
  ggplot2::geom_tile(color = "white", size = 0.8) +
  ggplot2::scale_fill_manual(
    values = c("#f7fbff", "#deebf7", "#c6dbef", "#9ecae1", "#6baed6"),  # 平和的蓝色渐变
    name = "Value",
    labels = c("1", "2", "3", "4", "5")
  ) +
  ggplot2::scale_x_continuous(name = "",breaks = 1:6, expand = c(0, 0)) +
  ggplot2::scale_y_continuous(name = "",breaks = 1:6, expand = c(0, 0)) +
  ggplot2::coord_equal() +
  ggplot2::theme_minimal(base_size = 13, base_family = "serif") +
  ggplot2::theme(
    panel.grid = ggplot2::element_blank(),
    panel.background = ggplot2::element_rect(fill = "white", color = NA),
    plot.title = ggplot2::element_text(face = "bold", hjust = 0.5, size = 16),
    plot.subtitle = ggplot2::element_text(hjust = 0.5, color = "gray40"),
    legend.position = "right",
    #legend.title = ggplot2::element_text(face = "bold"),
    axis.text = ggplot2::element_blank(),
    axis.ticks = ggplot2::element_blank()
  )