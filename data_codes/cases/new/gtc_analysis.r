depression = system.file('extdata/Depression.csv',package = 'gdverse') |> 
  readr::read_csv() |> 
  sf::st_as_sf(coords = c('X','Y'), crs = 4326)

zn = geosimilarity::zn

source("./utils/symbolize.r")
source("./utils/infotheo.r")
source("./utils/bootstrap.r")
source("./utils/naturedetector.r")

set.seed(2026)

gtc = readr::read_csv("./data_codes/cases/new/gtc.csv") |> 
  sf::st_as_sf(coords = c("X","Y"), crs = 4326) |> 
  dplyr::select(GTC, LakeArea, SurAlbedo, WinTem, SumTem, Pre, Elev)
gtc

nb = sdsfun::spdep_nb(gtc)

spEDM::fnn(gtc, "GTC", eps = stats::sd(gtc$GTC), nb = nb)
spEDM::fnn(gtc, "LakeArea", eps = stats::sd(gtc$LakeArea), nb = nb)
spEDM::fnn(gtc, "SurAlbedo", eps = stats::sd(gtc$SurAlbedo), nb = nb)
spEDM::fnn(gtc, "WinTem", eps = stats::sd(gtc$WinTem), nb = nb)
spEDM::fnn(gtc, "SumTem", eps = stats::sd(gtc$SumTem), nb = nb)
spEDM::fnn(gtc, "Pre", eps = stats::sd(gtc$Pre), nb = nb)
spEDM::fnn(gtc, "Elev", eps = stats::sd(gtc$Elev), nb = nb)

vars = c("GTC", "LakeArea", "SurAlbedo", "WinTem", "SumTem", "Pre", "Elev")

pat = infosp_symbolize(gtc, vars, E = 6, nb = nb)
pat[1:5,]
apply(pat, 2, infosp_entropy)

var_indices_combn = utils::combn(2:7, 2, simplify = FALSE)
var_combn = purrr::map_chr(var_indices_combn,
                           \(.l) paste(vars[.l[1]],"-",vars[.l[2]]))

patterns = 2:7 |> 
  purrr::map(\(.i) gen_pat_matrix(pat,1,.i)) |> 
  purrr::set_names(paste(vars[1],"-",vars[2:7]))

signal_g = 2:7 |> 
  purrr::map_dfr(\(.i) detect_nature_global(pat, 1, .i, normalize = F)) |> 
  dplyr::mutate(var = paste(vars[1],"-",vars[2:7]),
                signal = dplyr::if_else(
                  pro_p >= inh_p, 1, -1
                ))

cor_g = gtc |> 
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

asso_g = tibble::tibble(var = paste(vars[1],"-",vars[2:7]),
                        mi = purrr::map_dbl(2:7,
                                            \(.i) infosp_mi(pat, 1, .i, normalize = F)),
                        # asso = asso_real,
                        # asso_sig = purrr::map(boots, \(.b) .b >= asso_real) |> 
                        #             do.call(rbind, args = _) |> 
                        #             apply(2, \(.x) (1 + sum(.x,na.rm = TRUE)) / (length(.x) + 1)),
                        asso = purrr::map_dbl(2:7,
                                              \(.i) infosp_mi(pat, 1, .i, normalize = T))) |> 
        dplyr::left_join(cor_g, by = "var") |> 
        dplyr::left_join(signal_g, by = "var") |>
        dplyr::mutate(asso = asso * signal,
                      var = forcats::fct_relevel(var, paste(vars[1],"-",vars[2:7])))
readr::write_rds(asso_g, "./cases/hoval/hoval_asso.rds")

table1 = readr::read_rds("./cases/hoval/hoval_asso.rds") |> 
  tidyr::separate_wider_delim(var, delim = " - ", names = c("var1", "var2")) |> 
  dplyr::select(var1, var2, mi, asso, cor)
readr::write_csv(table1,"./cases/hoval/table1_data.csv")

# table1 |> 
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
readr::write_rds(asso_l,"./cases/hoval/asso_l.rds")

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
fig_asso_l =  asso_l |> 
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

