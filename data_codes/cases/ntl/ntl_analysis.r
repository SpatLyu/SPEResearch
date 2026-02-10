ntl = fs::dir_ls("./cases/ntl/", regexp = ".tif$") |> 
  terra::rast()
ntl[is.na(ntl)] = 0
terra::global(ntl,"range")

sh = terra::vect("https://geo.datav.aliyun.com/areas_v3/bound/310000.json")
terra::plot(ntl[[1]],col = viridis::inferno(200),axes = FALSE)
terra::plot(sh,add = TRUE,border = "white",lwd = 2)

source("./utils/symbolize.r")
source("./utils/infotheo.r")
source("./utils/naturedetector.r")

pat = infosp_symbolize(ntl,
                       names(ntl),
                       E = 10)

ntl_complexity = tibble::tibble(year = 2000:2024,
                                complexity = apply(pat,2,infosp_entropy))

ggplot2::ggplot(data = ntl_complexity) +
  ggplot2::geom_line(ggplot2::aes(x = year, y = complexity)) +
  ggplot2::theme_classic()

