# --- spatial observations ---

schematic_dir = "./schematics/"

cu = terra::rast(paste0(schematic_dir, "cu.tif"))

png(filename = paste0(schematic_dir, "x.png"), 
    width = 800, height = 800, res = 150, bg = "white")
terra::plot(cu[[1]], axes = FALSE, legend = FALSE, box = TRUE, border = "grey40",
            col = colorRampPalette(c("white", "firebrick"))(150))
dev.off()

png(filename = paste0(schematic_dir, "y.png"), 
    width = 800, height = 800, res = 150, bg = "white")
terra::plot(cu[[2]], axes = FALSE, legend = FALSE, box = TRUE,
            col = colorRampPalette(c("white", "steelblue"))(150))
dev.off()

png(filename = paste0(schematic_dir, "z.png"), 
    width = 800, height = 800, res = 150, bg = "white")
terra::plot(cu[[3]], axes = FALSE, legend = FALSE, box = TRUE,
            col = colorRampPalette(c("white", "forestgreen"))(150))
dev.off()

# --- reconstructed attractors ---

Mx = spEDM::embedded(cu,"cu",E = 10,tau = 1)
My = spEDM::embedded(cu,"industry",E = 10,tau = 1)
Mz = spEDM::embedded(cu,"ntl",E = 10,tau = 1)

png(filename = paste0(schematic_dir, "Mx.png"), 
    width = 800, height = 800, res = 150, bg = "white")
plot3D::scatter3D(
  Mx[,1], Mx[,5], Mx[,10],
  colvar = NULL, pch = 19, col = "firebrick",
  theta = 120, phi = 25, cex = 1.25, 
  bty = "b", axes = FALSE
)
dev.off()

png(filename = paste0(schematic_dir, "My.png"), 
    width = 800, height = 800, res = 150, bg = "white")
plot3D::scatter3D(
  My[,1], My[,5], My[,10],
  colvar = NULL, pch = 19, col = "steelblue",
  theta = 120, phi = 25, cex = 1.25, 
  bty = "b", axes = FALSE
)
dev.off()

png(filename = paste0(schematic_dir, "Mz.png"), 
    width = 800, height = 800, res = 150, bg = "white")
plot3D::scatter3D(
  Mz[,1], Mz[,5], Mz[,10],
  colvar = NULL, pch = 19, col = "forestgreen",
  theta = 120, phi = 25, cex = 1.25, 
  bty = "b", axes = FALSE
)
dev.off()
