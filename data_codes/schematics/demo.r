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

sim = matrix(c(
  5, 5, 5, 4, 3, 3,
  5, 2, 4, 4, 3, 4,  
  5, 4, 3, 1, 2, 3,  
  4, 1, 1, 2, 3, 2, 
  1, 1, 2, 2, 3, 2,
  1, 2, 2, 1, 2, 3   
), nrow = 6, byrow = TRUE) |> 
  terra::rast()
names(sim) = "simx"
sim$simy = 5*abs(cos(sim$simx))
terra::plot(sim)
sim.df = terra::as.data.frame(sim, xy = TRUE)

fig_simx = sim.df |>  
  ggplot2::ggplot(ggplot2::aes(x = x, y = y, fill = factor(simx))) +
  ggplot2::geom_tile(color = "white", size = 0.8) +
  ggplot2::scale_fill_manual(
    values = c("#c7e9b4","#7fcdbb","#41b6c4","#2c7fb8","#253494"), 
    #values = c("#c6dbef","#9ecae1","#6baed6","#3182bd","#08519c"), 
    name = "Value",
    labels = c("1", "2", "3", "4", "5")
  ) +
  ggplot2::scale_x_continuous(name = "",breaks = 1:6, expand = c(0, 0)) +
  ggplot2::scale_y_continuous(name = "",breaks = 1:6, expand = c(0, 0)) +
  ggplot2::coord_equal() +
  ggplot2::theme_minimal(base_size = 12.5, base_family = "serif") +
  ggplot2::theme(
    panel.grid = ggplot2::element_blank(),
    panel.background = ggplot2::element_rect(fill = "white", color = NA),
    legend.position = "right",
    #legend.title = ggplot2::element_text(face = "bold"),
    axis.text = ggplot2::element_blank(),
    axis.ticks = ggplot2::element_blank()
  )
fig_simx + ggview::canvas(3.25,2.75)

fig_simy = sim.df |> 
  ggplot2::ggplot(ggplot2::aes(x = x, y = y,
                  fill = factor(simy))) +
  ggplot2::geom_tile(color = "white", size = 0.8) +
  ggplot2::scale_fill_manual(
    values = c("#c7e9b4","#7fcdbb","#41b6c4","#2c7fb8","#253494"), 
    #values = c("#c6dbef","#9ecae1","#6baed6","#3182bd","#08519c"), 
    name = "Value",
    labels = c("1", "2", "3", "4", "5")
  ) +
  ggplot2::scale_x_continuous(name = "",breaks = 1:6, expand = c(0, 0)) +
  ggplot2::scale_y_continuous(name = "",breaks = 1:6, expand = c(0, 0)) +
  ggplot2::coord_equal() +
  ggplot2::theme_minimal(base_size = 12.5, base_family = "serif") +
  ggplot2::theme(
    panel.grid = ggplot2::element_blank(),
    panel.background = ggplot2::element_rect(fill = "white", color = NA),
    legend.position = "right",
    #legend.title = ggplot2::element_text(face = "bold"),
    axis.text = ggplot2::element_blank(),
    axis.ticks = ggplot2::element_blank()
  )
fig_simy + ggview::canvas(3.25,2.75)

cor.test(sim.df$simx, sim.df$simy, method = "pearson")
cor.test(sim.df$simx, sim.df$simy, method = "spearman")
