ntl = fs::dir_ls("./cases/ntl/", regexp = ".tif$") |> 
  terra::rast()
terra::plot(ntl[[1]])

source("./utils/symbolize.r")
source("./utils/infotheo.r")
source("./utils/naturedetector.r")

pat = infosp_symbolize(ntl,
                       names(ntl),
                       E = 10)

apply(pat,2,infosp_entropy)
