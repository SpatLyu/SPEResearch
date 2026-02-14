source("./utils/symbolize.r")
source("./utils/infotheo.r")
source("./utils/naturedetector.r")

vars = c("hoval","inc","crime")

colu = system.file("case/columbus.gpkg",package="spEDM") |> 
  sf::read_sf() |> 
  dplyr::select(dplyr::all_of(vars))
plot(colu)

map_colu = tmap::tm_shape(colu) +
  tmap::tm_polygons(
    fill = c("hoval", "inc", "crime"), col = "grey40",
    fill.scale = tmap::tm_scale(values = "-matplotlib.rd_yl_bu",
                                n = 5, style = "jenks"),
    fill.legend = tmap::tm_legend(title = "")
  ) +
  tmap::tm_layout(
    panel.label.size = 2.95,
    legend.text.size = 1.75
  )
tmap::tmap_save(map_colu,"./cases/hoval/hoval_map.png",
                width = 6.5, height = 9.05,dpi = 300)

spEDM::fnn(colu,"hoval",eps = stats::sd(colu$hoval))
spEDM::fnn(colu,"inc",eps = stats::sd(colu$inc))
spEDM::fnn(colu,"crime",eps = stats::sd(colu$crime))

pat = infosp_symbolize(colu, vars, E = 5)
pat[1:5,]
apply(pat,2,infosp_entropy)

var_indices_combn = utils::combn(1:3,2,simplify = FALSE)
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
#ppcor::pcor(colu_df)

asso_g = tibble::tibble(var = var_combn,
                        mi = purrr::map_dbl(var_indices_combn,
                                            \(.l) infosp_mi(pat,.l[1],.l[2],normalize = F)),
                        asso = purrr::map_dbl(var_indices_combn,
                                              \(.l) infosp_mi(pat,.l[1],.l[2],normalize = T))) |> 
        dplyr::left_join(cor_g, by = "var") |> 
        dplyr::left_join(signal_g, by = "var") |>
        dplyr::mutate(asso = asso * signal) # |> 
        # tidyr::separate_wider_delim(var, " - ", names = c("var1","var2")) |> 
        # dplyr::mutate(dplyr::across(1:2,\(.x) forcats::fct_relevel(.x,vars)))

fig_signal_g = asso_g |> 
  dplyr::select(var, pro_p, inh_p) |> 
  tidyr::pivot_longer(
    cols = c(pro_p, inh_p),
    names_to = "type",
    values_to = "value"
  ) |> 
  dplyr::mutate(
    type = factor(type,
                  levels = c("pro_p", "inh_p"),
                  labels = c("promote", "inhibit")),
    var = forcats::fct_relevel(var, var_combn)
  ) |> 
   ggplot2::ggplot(ggplot2::aes(x = 2, y = value, fill = type)) +
    ggplot2::geom_col(width = 1, color = "white") +
    ggplot2::coord_polar(theta = "y") +
    ggplot2::xlim(0.5, 2.5) +
    ggplot2::facet_wrap(~var, ncol = 1) +
    ggplot2::scale_fill_manual(
      name = "",
      values = c("promote" = "#f37252", "inhibit" = "#7ecdd2")
    ) +
    ggplot2::theme_void() +
    ggplot2::theme(
      legend.position = "bottom",
      legend.text = ggplot2::element_text(size = 15),
      strip.text = ggplot2::element_text(size = 15)
    )
fig_signal_g + ggview::canvas(2.75,6.5,dpi = 300)
ggview::save_ggplot(fig_signal_g + ggview::canvas(2.75,6.5,dpi = 300),
                    "./cases/hoval/global_signal.png")

fig_cor = ggplot2::ggplot(data = cor_g,
                          ggplot2::aes(x = var1, y = var2)) +
    ggplot2::geom_tile(color = "black", ggplot2::aes(fill = cor),
                       show.legend = FALSE) +
    ggplot2::geom_text(ggplot2::aes(label = round(cor,4)),
                       size = 5.5, color = "black", family = "serif") +
    ggplot2::scale_x_discrete(name = "",expand = c(0, 0)) +
    ggplot2::scale_y_discrete(name = "",expand = c(0, 0)) +
    ggplot2::scale_fill_gradient(name = "correlation",low = "#7ecdd2", high = "#f37252") +
    ggplot2::coord_equal() +
    ggplot2::theme_void() +
    ggplot2::theme(
      axis.text.x = ggplot2::element_text(angle = 0, family = "serif",size = 15),
      axis.text.y = ggplot2::element_text(color = "black", family = "serif",size = 15),
      legend.text = ggplot2::element_text(family = "serif"),
      legend.title = ggplot2::element_text(family = "serif"),
      legend.background = ggplot2::element_rect(fill = NA, color = NA),
      legend.direction = "horizontal",
      legend.position = "bottom",
      legend.key.width = ggplot2::unit(20, "pt"),
      panel.grid = ggplot2::element_blank(),
      panel.border = ggplot2::element_rect(color = "black", fill = NA)
    )
fig_cor + ggview::canvas(2.25,2.15,dpi = 300)

infosp_mi(pat,1,2)
infosp_mi(pat,1,2,normalize = T)
infosp_lmi(pat,1,2)

infosp_mi(pat,1,3)
infosp_mi(pat,1,3,normalize = T)
infosp_lmi(pat,1,3)

infosp_cmi(pat,1,2,3)
infosp_cmi(pat,1,2,3,normalize = T)
infosp_lcmi(pat,1,2,3)
infosp_cmi(pat,1,3,2)
infosp_cmi(pat,1,3,2,normalize = T)
infosp_cmi(pat,2,3,1)

asso_l = var_indices_combn |> 
  purrr::map_dfc(\(.l) infosp_lmi(pat,.l[1],.l[2])) |> 
  purrr::set_names(var_combn) |> 
  sf::st_set_geometry(sf::st_geometry(colu))
