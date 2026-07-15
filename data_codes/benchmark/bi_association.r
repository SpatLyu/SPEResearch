set.seed(2026)
nx = 20; ny = 20
grid_sf = sf::st_as_sf(tidyr::expand_grid(x = seq(1,nx), 
                                          y = seq(1,ny)),
                       coords = c("x", "y"))

x1 = gstat::gstat(formula = z ~ 1, dummy = TRUE, beta = 0,
                  model = gstat::vgm(psill = 1, model = "Gau", range = 5), 
                  nmax = 50) |>  
  stats::predict(newdata = grid_sf, nsim = 1) |> 
  tibble::as_tibble() |> 
  dplyr::pull(sim1)
x2 = sin(x1*pi)
x3 = cos(x1*pi)

sim = tibble::tibble(x1 = x1, 
                     x2 = x2,
                     x3 = x3) |> 
  sf::st_set_geometry(sf::st_geometry(grid_sf))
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
ggview::save_ggplot(fig_sim + ggview::canvas(4.35,2.75,dpi = 300),
                    "./benchmark/sim_bi.png")

spEDM::fnn(sim,"x1",eps = stats::sd(sim$x1))
spEDM::fnn(sim,"x2",eps = stats::sd(sim$x2))
spEDM::fnn(sim,"x3",eps = stats::sd(sim$x3))

source("./utils/symbolize.r")
source("./utils/infotheo.r")
source("./utils/bootstrap.r")
source("./utils/naturedetector.r")

vars = paste0("x",1:3)
var_indices_combn = utils::combn(1:3,2,simplify = FALSE)
var_combn = purrr::map_chr(var_indices_combn,
                           \(.l) paste(vars[.l[1]],"-",vars[.l[2]]))

pat = infosp_symbolize(sim,
                       c("x1","x2","x3"),
                       E = 6)
pat[1:5,]

signal_g = var_indices_combn |> 
  purrr::map_dfr(\(.l) detect_nature_global(pat,.l[1],.l[2],normalize = F)) |> 
  dplyr::mutate(var = var_combn,
                signal = dplyr::if_else(
                  pro_p >= inh_p, 1, -1
                ))

cor_g = sim |> 
  sf::st_drop_geometry() |> 
  psych::corr.test() |> 
  purrr::pluck("r") |> 
  as.data.frame() |> 
  tibble::rownames_to_column("var1") |> 
  tidyr::pivot_longer(-1,names_to = "var2",values_to = "cor") |> 
  dplyr::filter(var1 != var2) |> 
  dplyr::distinct(cor,.keep_all = TRUE) |> 
  dplyr::mutate(var = paste0(var1," - ",var2)) |> 
  dplyr::select(var,cor)
cor_sig = sim |> 
  sf::st_drop_geometry() |> 
  psych::corr.test() |> 
  purrr::pluck("p") |> 
  as.data.frame() |> 
  tibble::rownames_to_column("var1") |> 
  tidyr::pivot_longer(-1,names_to = "var2",values_to = "cor_sig") |> 
  dplyr::filter(var1 != var2) |> 
  dplyr::distinct(cor_sig,.keep_all = TRUE) |> 
  dplyr::mutate(var = paste0(var1," - ",var2)) |> 
  dplyr::select(var,cor_sig)
cor_g = dplyr::left_join(cor_g,cor_sig,by = "var")
#ppcor::pcor(sf::st_drop_geometry(sim))

ssh_g = gdverse::opgd(x1~.,data = sim,cores = 8) |> 
  purrr::pluck("factor") |> 
  dplyr::rename(var = variable,ssh_q = `Q-statistic`,ssh_sig = `P-value`) |> 
  dplyr::mutate(var = paste0("x1", " - ", var))

ssh_g = gdverse::opgd(x2~x3,data = sim,cores = 8) |> 
  purrr::pluck("factor") |> 
  dplyr::rename(var = variable,ssh_q = `Q-statistic`,ssh_sig = `P-value`) |> 
  dplyr::mutate(var = "x2 - x3") |> 
  dplyr::bind_rows(ssh_g)

source("./utils/bisam.r")

l_g = tibble::tibble(
  var = var_combn,
  l_statistic = var_indices_combn |> 
  purrr::map_dbl(\(.l) {
    nb =  sdsfun::spdep_nb(sim)
    dt = sf::st_drop_geometry(sim)
    bi_l_statistic(dt[, .l[1], drop = TRUE],
                   dt[, .l[2], drop = TRUE], nb)
  }))

# asso_real = purrr::map_dbl(var_indices_combn,
#                            \(.l) infosp_mi(pat,.l[1],.l[2],normalize = T))

# blocks = matrix(1:400,nrow = 20,byrow = TRUE) |> 
#   apply(1, rev) |> 
#   spEDM:::RcppDivideGrid(b = 10)

# boots = purrr::map(1:999, \(.i) sf::st_set_geometry(
#   sf::st_drop_geometry(sim)[infosp_sbp(blocks,1:400),],
#   sf::st_geometry(sim))) |> 
#   purrr::map(\(.s) {
#     .p = infosp_symbolize(.s,
#                           c("x1","x2","x3"),
#                           E = 6)
#     asso = purrr::map_dbl(var_indices_combn,
#                           \(.l) infosp_mi(.p,.l[1],.l[2],normalize = T))
#     return(asso)
#   })

asso_g = tibble::tibble(var = var_combn,
                        mi = purrr::map_dbl(var_indices_combn,
                                            \(.l) infosp_mi(pat,.l[1],.l[2],normalize = F)),
                        # asso = asso_real,
                        # asso_sig = purrr::map(boots, \(.b) .b >= asso_real) |> 
                        #             do.call(rbind, args = _) |> 
                        #             apply(2, \(.x) (1 + sum(.x,na.rm = TRUE)) / (length(.x) + 1)),
                        asso = purrr::map_dbl(var_indices_combn,
                                              \(.l) infosp_mi(pat,.l[1],.l[2],normalize = T))) |> 
        # dplyr::left_join(cor_g, by = "var") |> 
        dplyr::left_join(ssh_g, by = "var") |> 
        dplyr::left_join(l_g, by = "var") |> 
        dplyr::left_join(signal_g, by = "var") |>
        dplyr::mutate(asso = asso * signal)
readr::write_rds(asso_g,"./benchmark/bi_asso.rds")

fig_asso = readr::read_rds("./benchmark/bi_asso.rds") |>
  dplyr::select(var, asso, ssh_q, l_statistic) |>
  tidyr::pivot_longer(
    cols = c(asso, ssh_q, l_statistic),
    names_to = "metric",
    values_to = "value"
  ) |>
  dplyr::mutate(
    metric = factor(metric, 
                    levels = c("asso", "ssh_q", "l_statistic"),
                    labels = c("Pattern Association", "Power of Determinant", "L statistic"))
  ) |> 
  ggplot2::ggplot(ggplot2::aes(x = var, y = abs(value), fill = metric)) +
  ggplot2::geom_col(position = ggplot2::position_dodge(width = 0.8), width = 0.7) +
  ggplot2::scale_fill_manual(
    name = "",
    values = c("Pattern Association" = "#450a67", 
               "Power of Determinant" = "#f37252", 
               "L statistic" = "#7ecdd2")
  ) +
  ggplot2::scale_x_discrete(
    name = ""
  ) +
  ggplot2::scale_y_continuous(
    name = "Absolute Strength",
    limits = c(0, 0.5),
    breaks = seq(0, 0.5,by = 0.1),
    expand = c(0,0)
  ) +
  ggplot2::theme_bw(base_size = 15,base_family = "serif") +
  ggplot2::theme(
    legend.position = "inside",
    #legend.justification = c(-0.25, 1),
    legend.justification = c("left", "top"),
    legend.direction = "horizontal",
    legend.background = ggplot2::element_blank(),
    legend.text = ggplot2::element_text(size = 15.5),
    axis.text.x = ggplot2::element_text(size = 15.5),
    panel.grid.major.y = ggplot2::element_line(linetype = "dashed", linewidth = 0.3)
  )
fig_asso + ggview::canvas(6.85,2.85)
ggview::save_ggplot(fig_asso + ggview::canvas(6.85,2.85,dpi = 300),
                    "./benchmark/bi_asso.png")
