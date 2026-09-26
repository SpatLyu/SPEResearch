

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
                    levels = c("spe", "disce", "syme", "be"),
                    labels = c("Spatial Pattern Entropy",
                               "Discrete Entropy",
                               "Symbolic Entropy", 
                               "Boltzmann Configurational Entropy"))
  ) |> 
  dplyr::mutate(
    # Scale 'be' to fit the primary y-axis range for dual-axis plotting.
    # Original 'be' range: ~ -162,000 to -119,000
    # Mapped to primary y-axis visual range: ~ 1.36 to 6.52
    # Linear transformation: y_scaled = 0.00012 * value + 20.8
    value_scaled = dplyr::if_else(
      metric == "Boltzmann Configurational Entropy",
      0.00012 * value + 20.8,
      value
    )
  ) |>
  ggplot2::ggplot(ggplot2::aes(x = year, y = value_scaled, color = metric, group = metric)) +
  ggplot2::geom_point(size = 2.5) +
  ggplot2::geom_line(lwd = 1.5) +
  ggplot2::scale_x_continuous(name = "Year",
                              breaks = seq(2000,2025,by = 5),
                              limits = c(2000,2025)) +
  ggplot2::scale_y_continuous(
    name = "Complexity",
    breaks = seq(0.5,7.5,by = 1),
    limits = c(0.25,7.5),
    # Add the secondary (right) Y-axis for 'be'
    sec.axis = ggplot2::sec_axis(
      # Inverse transformation to map primary axis back to original 'be' values
      ~ (. - 20.8) / 0.00012, 
      name = "Boltzmann Configurational Entropy",
      # Set breaks corresponding to the scaled positions of -162k, -140k, -119k
      breaks = c(-162000, -140000, -119000),
      labels = c("-162,000", "-140,000", "-119,000")
    )
  ) +
  ggplot2::scale_color_manual(
      name = "",
      values = c("Spatial Pattern Entropy" = "#450a67",
                 "Discrete Entropy" = "#df5937",
                 "Symbolic Entropy" = "#a79b7a",
                 "Boltzmann Configurational Entropy" = "#0077b6")
      # values = c("Spatial Pattern Entropy" = "#450a67",
      #            "Discrete Entropy" = "#f37252", 
      #            "Symbolic Entropy" = "#f9b31b",
      #            "Boltzmann Configurational Entropy" = "#0077b6") 
  ) +
  ggplot2::theme_bw(base_family = "serif") +
  ggplot2::theme(
    legend.position = c(0.665,0.55),
    legend.direction = "vertical", #"horizontal"   
    legend.text = ggplot2::element_text(size = 17.5),    
    legend.background = ggplot2::element_blank(),
    legend.key.height = ggplot2::unit(0.95, "cm"),
    axis.text.x = ggplot2::element_text(size = 17.5),
    axis.text.y = ggplot2::element_text(size = 17.5),
    axis.title.x = ggplot2::element_text(size = 17.5),
    axis.title.y = ggplot2::element_text(size = 17.5),
    axis.title.y.right = ggplot2::element_text(size = 17.5, angle = 90),
    axis.text.y.right = ggplot2::element_text(size = 17.5),
    panel.grid.minor = ggplot2::element_blank()
  )
fig_ntl_comp + ggview::canvas(5.75,5.5)
ggview::save_ggplot(fig_ntl_comp + ggview::canvas(5.75,5.5,dpi = 300),
                    "./cases/ntl/ntl_complexity.png")
