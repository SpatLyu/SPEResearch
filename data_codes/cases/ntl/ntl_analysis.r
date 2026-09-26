

# ntl_grad = ntl
# terra::values(ntl_grad) = disc_p
# boltzmann_ent = bespatial::bes_g_cushman(ntl_grad,1000,independent = TRUE)

ntl_complexity = tibble::tibble(year = 2000:2024,
                                spe = apply(pat, 2, infosp_entropy),
                                spe_normalize = apply(pat, 2, infosp_entropy,normalize = TRUE),
                                syme = apply(sym_p, 2, infosp_entropy),
                                disce = apply(disc_p, 2, infosp_entropy),
                                be = dplyr::pull(boltzmann_ent, value))
readr::write_rds(ntl_complexity, "./cases/ntl/ntl_complexity.rds")

fig_ntl_comp = readr::read_rds("./cases/ntl/ntl_complexity.rds") |> 
  dplyr::select(-spe_normalize) |> 
  tidyr::pivot_longer(
    cols = c(spe, syme, disce, be),
    names_to = "metric",
    values_to = "value"
  ) |> 
  dplyr::mutate(
    metric = factor(metric, 
                    levels = c("be", "disce", "syme", "spe"),
                    labels = c("Boltzmann Configurational Entropy",
                               "Discrete Entropy",
                               "Symbolic Entropy", 
                               "Spatial Pattern Entropy"))
  ) |> 
  dplyr::mutate(
    value_scaled = dplyr::if_else(
      metric == "Boltzmann Configurational Entropy",
      0.00012 * value + 20.8,
      value
    )
  ) |>
  ggplot2::ggplot(ggplot2::aes(x = year, y = value_scaled, color = metric, group = metric)) +
  ggplot2::geom_line(lwd = 1.5) +
  ggplot2::geom_point(size = 2.5) +
  ggplot2::scale_x_continuous(name = "Year",
                              breaks = seq(2000,2025,by = 5),
                              limits = c(2000,2025)) +
  ggplot2::scale_y_continuous(
    name = "Entropy",
    breaks = seq(0.5,7.5,by = 1),
    limits = c(0.25,7.5),
    sec.axis = ggplot2::sec_axis(
      ~ (. - 20.8) / 0.00012, 
      name = "Boltzmann Configurational Entropy",
      breaks = c(-162000, -140000, -119000),
      labels = scales::label_parse()(c("-1.62 %*% 10^5", "-1.40 %*% 10^5", "-1.19 %*% 10^5"))
    )
  ) +
  ggplot2::scale_color_manual(
      name = "",
      values = c("Spatial Pattern Entropy" = "#450a67",
                 "Discrete Entropy" = "#df5937",
                 "Symbolic Entropy" = "#a79b7a",
                 "Boltzmann Configurational Entropy" = "#0077b6")
  ) +
  ggplot2::guides(color = ggplot2::guide_legend(nrow = 2, byrow = TRUE)) +
  ggplot2::theme_bw(base_family = "serif") +
  ggplot2::theme(
    legend.position = "bottom",
    legend.direction = "horizontal",   
    legend.text = ggplot2::element_text(size = 14),    
    legend.background = ggplot2::element_blank(),
    legend.key.height = ggplot2::unit(0.7, "cm"),
    legend.key.width = ggplot2::unit(1.2, "cm"),
    legend.spacing.x = ggplot2::unit(0.3, "cm"),
    legend.spacing.y = ggplot2::unit(0.1, "cm"),
    legend.margin = ggplot2::margin(t = 5, r = 0, b = 0, l = 0),
    axis.text.x = ggplot2::element_text(size = 17.5),
    axis.text.y = ggplot2::element_text(size = 17.5),
    axis.title.x = ggplot2::element_text(size = 17.5),
    axis.title.y = ggplot2::element_text(size = 17.5),
    axis.text.y.left = ggplot2::element_text(size = 17.5, angle = 90, hjust = 0.5),
    axis.title.y.right = ggplot2::element_text(size = 17.5, angle = 90),
    axis.text.y.right = ggplot2::element_text(size = 17.5, angle = 90, hjust = 0.5),
    panel.grid.minor = ggplot2::element_blank()
  )

fig_ntl_comp + ggview::canvas(5.95,5.5)
ggview::save_ggplot(fig_ntl_comp + ggview::canvas(5.95,5.5,dpi = 300),
                    "./cases/ntl/ntl_complexity.png")
