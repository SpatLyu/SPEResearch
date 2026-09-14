ntl = fs::dir_ls("./cases/ntl/", regexp = ".tif$") |> 
  terra::rast()
ntl[is.na(ntl)] = 0
terra::global(ntl, "range", na.rm = TRUE)

sh = terra::vect("https://geo.datav.aliyun.com/areas_v3/bound/310000.json")
terra::plot(ntl[[1]], col = viridis::inferno(200), axes = FALSE)
terra::plot(sh, add = TRUE, border = "white", lwd = 2)

map_ntl = tmap::tm_shape(ntl[[seq(5,20,by = 5)+1]]) +
  tmap::tm_raster(          
    col.scale = tmap::tm_scale_continuous(values = viridis::inferno(500),
                                          trans = "log1p"),
    col.legend = tmap::tm_legend(show = FALSE),
    col.free = FALSE       
  ) +
  tmap::tm_facets(ncol = 2) +
  tmap::tm_shape(sh) + 
  tmap::tm_borders(lwd = 1.5, col = "white") +
  tmap::tm_layout(
    frame = FALSE,
    panel.labels = c("2005", "2010", "2015", "2020"),
    panel.label.size = 1.2,
    panel.label.fontfamily = "serif",
    panel.label.fontface = "bold",
    panel.label.bg.color = "white",
    panel.label.bg.alpha = 0.8
  )
tmap::tmap_save(map_ntl, "./cases/ntl/ntl_map.png",
                width = 5.5, height = 5.5, dpi = 300)

source("./utils/symbolize.r")
source("./utils/infotheo.r")
source("./utils/naturedetector.r")

pat = infosp_symbolize(ntl, names(ntl), E = 10)

sym_p = seq_len(terra::nlyr(ntl)) |> 
  purrr::map(\(.l) {
    ntl_vals = terra::values(ntl[[.l]], na.rm = TRUE)[,1,drop = TRUE]
    m = stats::median(ntl_vals[ntl_vals > 0], na.rm = TRUE)
    return(terra::focal(ntl[[.l]], w = matrix(1, 3, 3), 
                     fun = \(x) {
                        if (is.na(x[5]) || all(is.na(x))) return(NA)
                        sum((x[!is.na(x)] >= m) == (x[5] >= m), na.rm = TRUE) 
                      }, fillvalue = 0))
  }) |> 
  terra::rast() |>
  terra::values(dataframe = TRUE)

disc_p = purrr::map(seq_len(terra::nlyr(ntl)),
                    \(.i) sdsfun::discretize_vector(
                            terra::values(ntl[[.i]], mat = TRUE)[,1,drop = TRUE],
                            n = 10, method = "natural"
                          )) |> 
  do.call(cbind, args = _)

set.seed(2026)
boltzmann_ent = bespatial::bes_g_cushman(ntl,1000,independent = TRUE)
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
