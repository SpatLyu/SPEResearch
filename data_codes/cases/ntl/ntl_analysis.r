ntl = fs::dir_ls("./cases/ntl/", regexp = ".tif$") |> 
  terra::rast()
sh = terra::vect("https://geo.datav.aliyun.com/areas_v3/bound/310000_full.json")
terra::plot(ntl[[25]])
terra::plot(sh,add = TRUE)

source("./utils/symbolize.r")
source("./utils/infotheo.r")
source("./utils/naturedetector.r")

pat = infosp_symbolize(ntl,
                       names(ntl),
                       E = 10)

apply(pat,2,infosp_entropy)
