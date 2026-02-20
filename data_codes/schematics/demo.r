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
sim$simy = 5*abs(cos(sim$simx)) # 1->3,3->5,5->1
terra::plot(sim)

sim.df = terra::as.data.frame(sim, xy = TRUE)
cor.test(sim.df$simx, sim.df$simy, method = "pearson")
cor.test(sim.df$simx, sim.df$simy, method = "spearman")

fig_sim =  sim.df |> 
  dplyr::mutate(dplyr::across(c(simx,simy),
                              \(.x) factor(.x,labels = 1:5))) |> 
  tidyr::pivot_longer(cols = c(simx,simy),
                      names_to = "var",
                      values_to = "val") |> 
  dplyr::mutate(var = factor(var, 
                             levels = c("simx", "simy"),
                             labels = c("x", "y"))) |>  
  ggplot2::ggplot(ggplot2::aes(x = x, y = y, fill = val)) +
  ggplot2::geom_tile(color = "white", linewidth = 0.8) +
  ggplot2::facet_wrap(~var, nrow = 1) +
  ggplot2::scale_fill_manual(
    values = c("#c7e9b4","#7fcdbb","#41b6c4","#2c7fb8","#253494"), 
    #values = c("#c6dbef","#9ecae1","#6baed6","#3182bd","#08519c"), 
    name = "Value",
    labels = c("1", "2", "3", "4", "5")
  ) +
  ggplot2::scale_x_continuous(name = "",breaks = 1:6, expand = c(0, 0)) +
  ggplot2::scale_y_continuous(name = "",breaks = 1:6, expand = c(0, 0)) +
  ggplot2::coord_equal() +
  ggplot2::theme_minimal(base_size = 15, base_family = "serif") +
  ggplot2::theme(
    panel.grid = ggplot2::element_blank(),
    panel.background = ggplot2::element_rect(fill = "white", color = NA),
    legend.position = "right",
    strip.text = ggplot2::element_text(size = 17.5),
    #legend.title = ggplot2::element_text(face = "bold"),
    axis.text = ggplot2::element_blank(),
    axis.ticks = ggplot2::element_blank()
  )
fig_sim + ggview::canvas(6.05,2.75)
ggview::save_ggplot(fig_sim + ggview::canvas(6.05,2.75,dpi = 300),
                    "./schematics/sim_demo.png")

fig_fnn = tibble::tibble(
  E = 1:4,
  fnn_x = spEDM::fnn(sim,"simx",eps = stats::sd(sim.df$simx)),
  fnn_y = spEDM::fnn(sim,"simy",eps = stats::sd(sim.df$simy))
) |> 
  tidyr::pivot_longer(cols = c(fnn_x, fnn_y),
                      names_to = "var", 
                      values_to = "fnn") |> 
  dplyr::mutate(var = factor(var,
                             levels = c("fnn_x", "fnn_y"),
                             labels = c("x","y"))) |> 
  ggplot2::ggplot(ggplot2::aes(x = E, y = fnn, color = var)) +
  ggplot2::geom_point(size = 2.5) + 
  ggplot2::geom_line(lwd = 1.5) +
  ggplot2::scale_x_continuous(name = "Embedding Dimension",
                              breaks = 1:4,
                              limits = c(1,4)) +
  ggplot2::scale_y_continuous(name = "FNN Ratio",
                              breaks = seq(0,0.65,by = 0.1),
                              limits = c(0,0.65)) +
  ggplot2::scale_color_manual(
    name = "",
    values = c("x" = "#6e7fbe",
               "y" = "#07c0c5")
  ) +
  ggplot2::theme_bw(base_family = "serif", base_size = 12.5) +
  ggplot2::theme(
    legend.position = "inside",
    legend.justification = c(0.9,0.95),
    #legend.justification = c("right","top"),
    legend.direction = "vertical", #"horizontal"   
    legend.text = ggplot2::element_text(size = 15),    
    legend.background = ggplot2::element_blank(),
    axis.text.x = ggplot2::element_text(size = 15),
    axis.text.y = ggplot2::element_text(size = 15),
    axis.title.x = ggplot2::element_text(size = 15),
    axis.title.y = ggplot2::element_text(size = 15),
    panel.grid.minor = ggplot2::element_blank()
  )
fig_fnn + ggview::canvas(3.25,2.75)
ggview::save_ggplot(fig_fnn + ggview::canvas(3.25,2.75,dpi = 300),
                    "./schematics/fnn_demo.png")

source("./utils/symbolize.r")
source("./utils/infotheo.r")
source("./utils/naturedetector.r")

pat = infosp_symbolize(sim,
                       names(sim),
                       E = 4) 
pat = pat[apply(pat,1,\(.x) all(!is.na(.x))),,drop = FALSE]  

pattern = gen_pat_matrix(pat,1,2)
pattern[is.na(pattern)] = 0
pattern = cbind(pattern,apply(pattern,1,sum))
pattern = rbind(pattern,apply(pattern,2,sum))
pattern

px = table(pat[,1,drop = TRUE]) / nrow(pat)
py = table(pat[,2,drop = TRUE]) / nrow(pat)
pxy = table(apply(pat,1,\(.x) paste(.x,collapse = "-"))) / nrow(pat)

fig_prob = tibble::tibble(
  vid = c(seq_along(px),
          seq_along(py),
          seq_along(pxy) - 6),
  var = c(rep("px",length(px)),
          rep("py",length(py)),
          rep("pxy",length(pxy))),
  val = c(px,py,pxy)
) |> 
  dplyr::mutate(var = factor(var,
                             levels = c("px", "py", "pxy"),
                             labels = c("P(x)", "P(y)", "P(x,y)"))) |> 
  ggplot2::ggplot(ggplot2::aes(x = vid, y = val, fill = var)) +
  ggplot2::geom_col(color = "white", linewidth = 0.75,show.legend = FALSE) +
  ggplot2::facet_wrap(~ var, ncol = 1) +
  ggplot2::scale_fill_manual(
    values = c("P(x)" = "#c6dbef",
               "P(y)" = "#6baed6", 
               "P(x,y)" = "#08519c")
    # values = c("P(x)" = "firebrick",
    #            "P(y)" = "steelblue", 
    #            "P(x,y)" = "forestgreen")
  ) +
  ggplot2::scale_x_continuous(
    name = "",
    expand = ggplot2::expansion(mult = c(0.05, 0.05))
  ) +
  ggplot2::scale_y_continuous(
    name = "",
    #labels = scales::percent_format(accuracy = 1),
    expand = ggplot2::expansion(mult = c(0, 0.05)),
    limits = c(0,0.35), breaks = seq(0,0.35,by = 0.1)
  ) +
  ggplot2::theme_bw(base_size = 20, base_family = "serif") +
  ggplot2::theme(
    panel.grid = ggplot2::element_blank(),
    strip.text = ggplot2::element_text(face = "bold", size = 20),
    strip.background = ggplot2::element_blank(),
    axis.text.x = ggplot2::element_blank(),
    axis.ticks.x = ggplot2::element_blank(),
    axis.text.y = ggplot2::element_blank(),
    axis.ticks.y = ggplot2::element_blank()
)
fig_prob + ggview::canvas(5.25,6.55)
ggview::save_ggplot(fig_prob + ggview::canvas(5.25,6.55,dpi = 300),
                    "./schematics/prob_demo.png")

fig_signal = detect_nature_global(pat,1,2) |> 
  tibble::as_tibble_row() |> 
  tidyr::pivot_longer(c(pro_p, inh_p),
                      names_to = "type",
                      values_to = "value") |> 
  dplyr::mutate(
    type = factor(type,
                  levels = c("pro_p", "inh_p"),
                  labels = c("positive", "negative"))
  ) |> 
  ggplot2::ggplot(ggplot2::aes(x = 2, y = value, fill = type)) +
  ggplot2::geom_col(width = 1, color = "white") +
  ggplot2::coord_polar(theta = "y") +
  ggplot2::xlim(0.5, 2.5) +
  ggplot2::scale_fill_manual(
    name = "",
    values = c("positive" = "#8cced4", 
               "negative" = "#c3e0b1")
  ) +
  ggplot2::theme_void(base_family = "serif") +
  ggplot2::theme(
    legend.position = "bottom",
    #legend.direction = "vertical",
    legend.text = ggplot2::element_text(size = 15)
  )
fig_signal + ggview::canvas(2.5,2.75)
ggview::save_ggplot(fig_signal + ggview::canvas(2.5,2.75,dpi = 300),
                    "./schematics/signal_demo.png")

apply(pat,2,infosp_entropy)
infosp_je(pat,1:2)
infosp_mi(pat,1,2)
infosp_mi(pat,1,2,normalize = T)
