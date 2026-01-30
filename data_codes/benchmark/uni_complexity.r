set.seed(42)

n = 64
grid_sf = sf::st_as_sf(tidyr::expand_grid(x = seq(1,sqrt(n) + 1), 
                                          y = seq(1,sqrt(n) + 1)),
                       coords = c("x", "y")) |> 
  sf::st_make_grid(cellsize = 1)
plot(grid_sf)
nb = sdsfun::spdep_nb(grid_sf)
listw = spdep::nb2listw(nb)

# simulate error 
u = spdgp::make_error(n, method = "normal")
# simulate x values based on uniform distribution
x = spdgp::make_x(n, method = "uniform")
# create x's according to an intercept and beta value
x_beta = spdgp::make_xb(x, c(1, 5))
# simulate y from error and the x_beta

sim = seq(0.05,0.8,by = 0.15) |> 
  purrr::map_dfc(\(.r) sdsfun::normalize_vector(spdgp::sim_sar(u, x_beta, listw, rho = .r))) |> 
  purrr::set_names(paste0("rho",1:6)) |> 
  sf::st_set_geometry(grid_sf)
plot(sim)

fig_sim = sim |> 
  dplyr::bind_cols(sdsfun::sf_coordinates(grid_sf)) |> 
  dplyr::rename(lon = X, lat = Y) |> 
  sf::st_drop_geometry() |> 
  tidyr::pivot_longer(cols = -c(lon,lat),
                      names_to = "var",
                      values_to = "val") |> 
ggplot2::ggplot(ggplot2::aes(x = lon, y = lat, fill = val)) +
  ggplot2::geom_tile() +
  viridis::scale_fill_viridis(option="mako", direction = -1) + # or fill it with the magma option
  ggplot2::coord_equal() +
  ggplot2::facet_wrap(~ var) +
  ggplot2::labs(fill='Simulated Variables') +
  ggplot2::theme_bw(base_family = "serif") +
  ggplot2::theme(
    strip.text.x = ggplot2::element_text(size = 15),
    strip.text.y.left = ggplot2::element_text(size = 15),
    strip.placement = "outside",
    panel.spacing = ggplot2::unit(0.2, "lines"),
    axis.text = ggplot2::element_blank(),
    axis.title = ggplot2::element_blank(),
    axis.ticks = ggplot2::element_blank(),
    panel.grid = ggplot2::element_blank(),
    panel.background = ggplot2::element_rect(fill = "transparent"),
    legend.title = ggplot2::element_text(size = 15),
    legend.position = "bottom",           
    legend.direction = "horizontal",
    legend.key.width = ggplot2::unit(1.1, "cm"),
    legend.key.height = ggplot2::unit(0.5, "cm"),
  )

fig_sim + ggview::canvas(4.35,2.75,dpi = 300)

grid_df = sf::st_drop_geometry(sim)
psych::corr.test(grid_df)

source("./utils/symbolize.r")
source("./utils/infotheo.r")

spEDM::fnn(sim,"rho1",eps = stats::sd(sim$rho1))
spEDM::fnn(sim,"rho2",eps = stats::sd(sim$rho2))
spEDM::fnn(sim,"rho3",eps = stats::sd(sim$rho3))
spEDM::fnn(sim,"rho4",eps = stats::sd(sim$rho4))
spEDM::fnn(sim,"rho5",eps = stats::sd(sim$rho5))
spEDM::fnn(sim,"rho6",eps = stats::sd(sim$rho6))

pat = infosp_symbolize(sim,
                       paste0("rho",1:6),
                       E = 5)
pat

apply(pat,2,infosp_entropy)
apply(pat,2,infosp_entropy,normalize = TRUE)

infosp_mi(pat,1,2)

sdsfun::moran_test(sim)
