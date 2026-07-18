source("./utils/symbolize.r")
source("./utils/infotheo.r")
source("./utils/bootstrap.r")
source("./utils/naturedetector.r")
source("./utils/bisam.r")

vars = c("hoval", "inc", "crime", "open", "plumb", "discbd")

colu = system.file("case/columbus.gpkg", package = "spEDM") |> 
  sf::read_sf() |> 
  dplyr::select(dplyr::all_of(vars))
plot(colu)

map_colu = tmap::tm_shape(colu) +
  tmap::tm_polygons(
    fill = vars, col = "grey40",
    fill.scale = tmap::tm_scale(values = c("#c7e9b4",
                                           "#7fcdbb",
                                           "#41b6c4",
                                           "#2c7fb8",
                                           "#253494"),
                                n = 5, style = "jenks"),
    fill.legend = tmap::tm_legend(title = "", position = c("left", "top"))
  ) +
  tmap::tm_facets(ncol = 3) + 
  tmap::tm_layout(
    panel.label.fontfamily = "serif",
    panel.label.size = 3.5,
    panel.label.height = 3.5,
    legend.text.fontfamily = "serif",
    legend.text.size = 1.75
  )
tmap::tmap_save(map_colu, "./cases/hoval/hoval_map.png",
                width = 25.5, height = 18.75, dpi = 300)

spEDM::fnn(colu, "hoval", eps = stats::sd(colu$hoval))
spEDM::fnn(colu, "inc", eps = stats::sd(colu$inc))
spEDM::fnn(colu, "crime", eps = stats::sd(colu$crime))
spEDM::fnn(colu, "open", eps = stats::sd(colu$open))
spEDM::fnn(colu, "plumb", eps = stats::sd(colu$plumb))
spEDM::fnn(colu, "discbd", eps = stats::sd(colu$discbd))

pat = infosp_symbolize(colu, vars, E = 3)
pat[1:5,]
apply(pat, 2, infosp_entropy)

patterns = 2:6 |> 
  purrr::map(\(.i) gen_pat_matrix(pat, 1, .i)) |> 
  purrr::set_names(paste0(vars[1],"-",vars[2:6]))

signal_g = 2:6 |> 
  purrr::map_dfr(\(.i) detect_nature_global(pat,1,.i,normalize = F)) |> 
  dplyr::mutate(var = paste0(vars[1],"-",vars[2:6]),
                signal = dplyr::if_else(
                  pro_p >= inh_p, 1, -1
                ))

cor_g = colu |> 
  sf::st_drop_geometry() |> 
  psych::corr.test() |> 
  purrr::pluck("r") |> 
  as.data.frame() |> 
  tibble::rownames_to_column("var1") |> 
  tidyr::pivot_longer(-1, names_to = "var2", values_to = "cor") |> 
  dplyr::filter(var1 != var2) |> 
  dplyr::distinct(cor, .keep_all = TRUE) |> 
  dplyr::mutate(var = paste0(var1,"-",var2)) |> 
  dplyr::select(var, cor)

ssh_g = gdverse::opgd("hoval ~ .", data = colu, cores = 6) |> 
  purrr::pluck("factor") |> 
  dplyr::rename(var = variable, ssh_q = `Q-statistic`, ssh_sig = `P-value`) |> 
  dplyr::mutate(var = paste0("hoval", "-", var))

l_g = tibble::tibble(
  var = paste0(vars[1],"-",vars[2:6]),
  l_statistic = 2:6 |> 
  purrr::map_dbl(\(.i) {
    nb = sdsfun::spdep_nb(colu)
    dt = sf::st_drop_geometry(colu)
    bi_l_statistic(dt[, 1, drop = TRUE],
                   dt[, .i, drop = TRUE], nb)
  }))

asso_g = tibble::tibble(var = paste0(vars[1],"-",vars[2:6]),
                        mi = purrr::map_dbl(2:6,
                                            \(.i) infosp_mi(pat,1,.i,normalize = F)),
                        asso = purrr::map_dbl(2:6,
                                              \(.i) infosp_mi(pat,1,.i,normalize = T))) |> 
        dplyr::left_join(cor_g, by = "var") |> 
        dplyr::left_join(ssh_g, by = "var") |> 
        dplyr::left_join(l_g, by = "var") |> 
        dplyr::left_join(signal_g, by = "var") |>
        dplyr::mutate(asso = asso * signal,
                      var = forcats::fct_relevel(var, paste0(vars[1],"-",vars[2:6]))) |> 
        dplyr::arrange(dplyr::desc(mi))
readr::write_rds(asso_g, "./cases/hoval/hoval_asso.rds")

table = readr::read_rds("./cases/hoval/hoval_asso.rds") |> 
  tidyr::separate_wider_delim(var, delim = "-", names = c("var1", "var2")) |> 
  dplyr::select(var1, var2, mi, asso, cor, ssh_q, l_statistic)
readr::write_csv(table, "./cases/hoval/table_data.csv")

fig_signal_g = readr::read_rds("./cases/hoval/hoval_asso.rds") |> 
  dplyr::select(var, pro_p, inh_p) |> 
  tidyr::pivot_longer(
    cols = c(pro_p, inh_p),
    names_to = "type",
    values_to = "value"
  ) |> 
  dplyr::mutate(
    type = factor(type,
                  levels = c("pro_p", "inh_p"),
                  labels = c("positive", "negative"))
  ) |> 
   ggplot2::ggplot(ggplot2::aes(x = 2, y = value, fill = type)) +
    ggplot2::geom_col(width = 1, color = "white") +
    ggplot2::coord_polar(theta = "y") +
    ggplot2::xlim(0.5, 2.5) +
    ggplot2::facet_wrap(~var, nrow = 1) +
    ggplot2::scale_fill_manual(
      name = "",
      values = c("positive" = "#8cced4", 
                 "negative" = "#c3e0b1")
      # values = c("positive" = "#f37252", 
      #            "negative" = "#7ecdd2")
    ) +
    ggplot2::theme_void(base_family = "serif") +
    ggplot2::theme(
      legend.position = "bottom",
      legend.text = ggplot2::element_text(size = 15),
      strip.text = ggplot2::element_text(size = 15)
    )
fig_signal_g + ggview::canvas(6.5, 2.15, dpi = 300)
ggview::save_ggplot(fig_signal_g + ggview::canvas(6.5, 2.15, dpi = 300),
                    "./cases/hoval/global_signal.png")

asso_l = purrr::map_dfc(2:6,
                        \(.i) infosp_lmi(pat, 1, .i)) |> 
  purrr::set_names(paste0(vars[1],"-",vars[2:6])) |> 
  sf::st_set_geometry(sf::st_geometry(colu))
readr::write_rds(asso_l, "./cases/hoval/asso_l.rds")

var_indices_combn = utils::combn(1:3, 2, simplify = FALSE)
var_combn = purrr::map_chr(var_indices_combn,
                           \(.l) paste(vars[.l[1]],"-",vars[.l[2]]))

patterns = var_indices_combn |> 
  purrr::map(\(.l) gen_pat_matrix(pat,.l[1],.l[2])) |> 
  purrr::set_names(var_combn)

signal_g = var_indices_combn |> 
  purrr::map_dfr(\(.l) detect_nature_global(pat,.l[1],.l[2],normalize = F)) |> 
  dplyr::mutate(var = var_combn,
                signal = dplyr::if_else(
                  pro_p >= inh_p, 1, -1
                ))

cor_g = colu |> 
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

ssh_g = gdverse::opgd("hoval ~ .", data = colu, cores = 6) |> 
  purrr::pluck("factor") |> 
  dplyr::rename(var = variable, ssh_q = `Q-statistic`, ssh_sig = `P-value`) |> 
  dplyr::mutate(var = paste0("hoval", " - ", var))

ssh_g = gdverse::opgd("inc ~ crime", data = colu, cores = 6) |> 
  purrr::pluck("factor") |> 
  dplyr::rename(var = variable, ssh_q = `Q-statistic`, ssh_sig = `P-value`) |> 
  dplyr::mutate(var = "inc - crime") |> 
  dplyr::bind_rows(ssh_g)

l_g = tibble::tibble(
  var = var_combn,
  l_statistic = var_indices_combn |> 
  purrr::map_dbl(\(.l) {
    nb = sdsfun::spdep_nb(colu)
    dt = sf::st_drop_geometry(colu)
    bi_l_statistic(dt[, .l[1], drop = TRUE],
                   dt[, .l[2], drop = TRUE], nb)
  }))

# set.seed(2026)
# asso_real = purrr::map_dbl(var_indices_combn,
#                            \(.l) infosp_mi(pat,.l[1],.l[2],normalize = T))

# blocks = colu |> 
#   sdsfun::spdep_nb() |> 
#   spEDM:::RcppDivideLattice(b = 4)

# boots = purrr::map(1:99, \(.i) sf::st_set_geometry(
#   sf::st_drop_geometry(colu)[infosp_sbp(blocks,seq_along(blocks)),],
#   sf::st_geometry(colu))) |> 
#   purrr::map(\(.s) {
#     .p = infosp_symbolize(.s,
#                           c("hoval", "inc", "crime"),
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
        dplyr::left_join(cor_g, by = "var") |> 
        dplyr::left_join(ssh_g, by = "var") |> 
        dplyr::left_join(l_g, by = "var") |> 
        dplyr::left_join(signal_g, by = "var") |>
        dplyr::mutate(asso = asso * signal,
                      var = forcats::fct_relevel(var,var_combn))
readr::write_rds(asso_g, "./cases/hoval/hoval_asso.rds")

table = readr::read_rds("./cases/hoval/hoval_asso.rds") |> 
  tidyr::separate_wider_delim(var, delim = " - ", names = c("var1", "var2")) |> 
  dplyr::select(var1, var2, mi, asso, cor, ssh_q, l_statistic)
readr::write_csv(table, "./cases/hoval/table_data.csv")

# table |> 
#   gt::gt() |>
#   gt::fmt_number(
#     columns = c("mi", "asso", "cor"),
#     decimals = 4,
#     use_seps = FALSE
#   ) |>
#   gt::cols_label(
#     var1 = "variable1",
#     var2 = "variable2",
#     mi   = "mutual information",
#     asso = "pattern association",
#     cor  = "correlation"
#   ) |>  
#   gt::as_latex()

asso_l = purrr::map_dfc(var_indices_combn,
                        \(.l) infosp_lmi(pat,.l[1],.l[2])) |> 
  purrr::set_names(var_combn) |> 
  sf::st_set_geometry(sf::st_geometry(colu))
readr::write_rds(asso_l, "./cases/hoval/asso_l.rds")

fig_signal_g = readr::read_rds("./cases/hoval/hoval_asso.rds") |> 
  dplyr::select(var, pro_p, inh_p) |> 
  tidyr::pivot_longer(
    cols = c(pro_p, inh_p),
    names_to = "type",
    values_to = "value"
  ) |> 
  dplyr::mutate(
    type = factor(type,
                  levels = c("pro_p", "inh_p"),
                  labels = c("positive", "negative"))
  ) |> 
   ggplot2::ggplot(ggplot2::aes(x = 2, y = value, fill = type)) +
    ggplot2::geom_col(width = 1, color = "white") +
    ggplot2::coord_polar(theta = "y") +
    ggplot2::xlim(0.5, 2.5) +
    ggplot2::facet_wrap(~var, ncol = 1) +
    ggplot2::scale_fill_manual(
      name = "",
      values = c("positive" = "#8cced4", 
                 "negative" = "#c3e0b1")
      # values = c("positive" = "#f37252", 
      #            "negative" = "#7ecdd2")
    ) +
    ggplot2::theme_void(base_family = "serif") +
    ggplot2::theme(
      legend.position = "bottom",
      legend.text = ggplot2::element_text(size = 15),
      strip.text = ggplot2::element_text(size = 15)
    )
fig_signal_g + ggview::canvas(2.75,6.5,dpi = 300)
ggview::save_ggplot(fig_signal_g + ggview::canvas(2.75,6.5,dpi = 300),
                    "./cases/hoval/global_signal.png")

loadNamespace("sf")
asso_l = readr::read_rds("./cases/hoval/asso_l.rds")
fig_asso_l = asso_l |> 
  tmap::tm_shape() +
  tmap::tm_polygons(
    fill = names(sf::st_drop_geometry(asso_l)), col = "grey40",
    fill.scale = tmap::tm_scale(values = c("#c7e9b4",
                                           "#7fcdbb",
                                           "#41b6c4",
                                           "#2c7fb8",
                                           "#253494"),
                                n = 5, style = "jenks",
                                label.na = "Embedding deficit"),
    fill.legend = tmap::tm_legend(title = "")
  ) +
  tmap::tm_layout(
    panel.label.fontfamily = "serif",
    panel.label.size = 2.95,
    legend.text.size = 1.75
  )
tmap::tmap_save(fig_asso_l,"./cases/hoval/hoval_local_asso.png",
                width = 6.5, height = 9.05, dpi = 300)
