# --- spatial observations ---

schematic_dir = "./schematics/"

obs = terra::rast(paste0(schematic_dir, "obs.tif"))

png(filename = paste0(schematic_dir, "x.png"), 
    width = 800, height = 800, res = 150, bg = "white")
terra::plot(obs[["x"]], axes = FALSE, legend = FALSE, box = TRUE, border = "grey40",
            col = colorRampPalette(c("white", "firebrick"))(150))
dev.off()

png(filename = paste0(schematic_dir, "y.png"), 
    width = 800, height = 800, res = 150, bg = "white")
terra::plot(obs[["y"]], axes = FALSE, legend = FALSE, box = TRUE,
            col = colorRampPalette(c("white", "steelblue"))(150))
dev.off()

png(filename = paste0(schematic_dir, "z.png"), 
    width = 800, height = 800, res = 150, bg = "white")
terra::plot(obs[["z"]], axes = FALSE, legend = FALSE, box = TRUE,
            col = colorRampPalette(c("white", "forestgreen"))(150))
dev.off()

# --- reconstructed attractors ---

Mx = spEDM::embedded(obs,"x",E = 10,tau = 1)
My = spEDM::embedded(obs,"y",E = 10,tau = 1)
Mz = spEDM::embedded(obs,"z",E = 10,tau = 1)

png(filename = paste0(schematic_dir, "Mx.png"), 
    width = 800, height = 800, res = 150, bg = "white")
plot3D::scatter3D(
  Mx[,1], Mx[,5], Mx[,10],
  colvar = NULL, pch = 19, col = "firebrick",
  theta = 120, phi = 25, cex = 0.75, 
  bty = "b", axes = FALSE
)
dev.off()

png(filename = paste0(schematic_dir, "My.png"), 
    width = 800, height = 800, res = 150, bg = "white")
plot3D::scatter3D(
  My[,1], My[,5], My[,10],
  colvar = NULL, pch = 19, col = "steelblue",
  theta = 120, phi = 25, cex = 0.75, 
  bty = "b", axes = FALSE
)
dev.off()

png(filename = paste0(schematic_dir, "Mz.png"), 
    width = 800, height = 800, res = 150, bg = "white")
plot3D::scatter3D(
  Mz[,1], Mz[,5], Mz[,10],
  colvar = NULL, pch = 19, col = "forestgreen",
  theta = 120, phi = 25, cex = 0.75, 
  bty = "b", axes = FALSE
)
dev.off()

# --- signature spaces ---

Sx = t(apply(Mx, 1, diff))
Sy = t(apply(My, 1, diff))
Sz = t(apply(Mz, 1, diff))

png(filename = paste0(schematic_dir, "Sx.png"), 
    width = 800, height = 800, res = 150, bg = "white")
plot3D::scatter3D(
  Sx[,1], Sx[,4], Sx[,9],
  colvar = NULL, pch = 19, col = "firebrick",
  theta = 120, phi = 25, cex = 0.75, 
  bty = "b", axes = FALSE
)
dev.off()

png(filename = paste0(schematic_dir, "Sy.png"), 
    width = 800, height = 800, res = 150, bg = "white")
plot3D::scatter3D(
  Sy[,1], Sy[,4], Sy[,9],
  colvar = NULL, pch = 19, col = "steelblue",
  theta = 120, phi = 25, cex = 0.75, 
  bty = "b", axes = FALSE
)
dev.off()

png(filename = paste0(schematic_dir, "Sz.png"), 
    width = 800, height = 800, res = 150, bg = "white")
plot3D::scatter3D(
  Sz[,1], Sz[,4], Sz[,9],
  colvar = NULL, pch = 19, col = "forestgreen",
  theta = 120, phi = 25, cex = 0.75, 
  bty = "b", axes = FALSE
)
dev.off()

# --- pattern spaces ---

GenSymbolicPatterns = \(v){
  if (all(!is.na(v))) {
    res = ifelse(v > 0,
                 rep(3,length(v)),
                 ifelse(v < 0, rep(1,length(v)), rep(2,length(v))))
    return(paste0(res,collapse = ""))
  } else {
    return(NA)
  }
}

Px = apply(Sx[,c(1,4)], 1, GenSymbolicPatterns)
Py = apply(Sy[,c(1,4)], 1, GenSymbolicPatterns)
Pz = apply(Sz[,c(1,4)], 1, GenSymbolicPatterns)

table(Px) / length(Px)
table(Py) / length(Py)
table(Pz) / length(Pz)

infotheo::entropy(Px)
infotheo::entropy(Py)
infotheo::entropy(Pz)

infotheo::mutinformation(Px,Py)
infotheo::mutinformation(Px,Pz)
infotheo::mutinformation(Py,Pz)

# ps = obs
# terra::values(ps[[1]]) = Px
# terra::values(ps[[2]]) = Py
# terra::values(ps[[3]]) = Pz
# terra::plot(ps)

obsp = tibble::tibble(x = Px,
                      y = Py,
                      z = Pz) |> 
  tidyr::pivot_longer(
    cols = c(x, y, z),
    names_to = "var",
    values_to = "pattern"
  ) |> 
  dplyr::group_by(var,pattern) |> 
  dplyr::summarise(count = dplyr::n()) |> 
  dplyr::ungroup() |> 
  dplyr::mutate(
    pattern = forcats::fct_relevel(pattern, 
        c("11", "12", "13", "21", "22", "23", "31", "32", "33")),
    pattern_arrow = dplyr::case_match(
        pattern,
        "11" ~ "\u21d8\u21d8",   # ⇘⇘
        "12" ~ "\u21d8\u21d2",   # ⇘⇒
        "13" ~ "\u21d8\u21d7",   # ⇘⇗
        "21" ~ "\u21d2\u21d8",   # ⇒⇘
        "22" ~ "\u21d2\u21d2",   # ⇒⇒
        "23" ~ "\u21d2\u21d7",   # ⇒⇗
        "31" ~ "\u21d7\u21d8",   # ⇗⇘
        "32" ~ "\u21d7\u21d2",   # ⇗⇒
        "33" ~ "\u21d7\u21d7"    # ⇗⇗
    ),
    prob = count / length(Px)
)

fig_p = ggplot2::ggplot(obsp, ggplot2::aes(x = pattern_arrow, y = prob, fill = var)) +
  ggplot2::geom_col(color = "white", linewidth = 0.75) +
  ggplot2::scale_fill_manual(
    values = c(x = "firebrick",
               y = "steelblue", 
               z = "forestgreen")
  ) +
  ggplot2::facet_wrap(~ var, ncol = 1) +
  ggplot2::scale_y_continuous(
    labels = scales::percent_format(accuracy = 1),
    expand = ggplot2::expansion(mult = c(0, 0.05)),
    limits = c(0,0.75), breaks = seq(0,0.75,by = 0.25)
  ) +
  ggplot2::labs(
    x = "",
    y = "Probability",
    fill = NULL
  ) +
  ggplot2::theme_bw(base_size = 15, base_family = "serif") +
  ggplot2::theme(
    panel.grid.minor = ggplot2::element_blank(),
    legend.position = "none",  
    strip.text = ggplot2::element_text(face = "bold", size = 20),
    axis.text.x = ggplot2::element_text(size = 20)
)
fig_p + ggview::canvas(5.25,3.75)
ggview::save_ggplot(fig_p + ggview::canvas(5.25,3.75,dpi = 300),
                    paste0(schematic_dir,"/probs.png"))

# --- information theory ---

##############################################################
# 1. Two variable Venn diagram for X and Y (see infotheo.tex)
#    Terms shown: H(X), H(Y), I(X;Y), H(X|Y), H(Y|X)
##############################################################

ggVennDiagram::ggVennDiagram(
  x = list(x = Px,y = Py),
  category.names = c("H(x)","H(y)"),
  label = "none", 
) +
  ggplot2::scale_fill_gradient(low = "#F4FAFF", high = "#2C7FB8") +
  ggplot2::theme_void() +
  ggplot2::theme(legend.position = "none")

################################################################
# 2. Three variable Venn diagram for X, Y, Z (see infotheo.tex)
#    Terms shown: H(X|Y,Z), H(Y|X,Z), H(Z|X,Y),
#                 I(X;Y), I(X;Z), I(Y;Z),
#                 I(X;Y|Z), I(X;Z|Y), I(Y;Z|X), I(X;Y;Z)
################################################################

ggVennDiagram::ggVennDiagram(
  x = list(x = Px,y = Py,z = Pz),
  category.names = c("H(x)","H(y)","H(z)"),
  label = "none", 
) +
  ggplot2::scale_fill_gradient(low = "#F7FCF5", high = "#238B45") +
  ggplot2::theme_void() +
  ggplot2::theme(legend.position = "none")

# draw information theory schematic by tikz and export to png
pdftools::pdf_convert(pdf = "./schematics/infotheo.pdf", 
                      filenames = "./schematics/infotheo.png", 
                      dpi = 600)
