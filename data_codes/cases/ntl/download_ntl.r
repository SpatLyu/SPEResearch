


library(rgee)
ee_Initialize(drive = TRUE, gcs = TRUE)

library(sf)
library(terra)

ntl = ee$ImageCollection("projects/sat-io/open-datasets/npp-viirs-ntl")

sh = sf::read_sf("https://geo.datav.aliyun.com/areas_v3/bound/310000_full.json")
plot(sf::st_geometry(sh))
plot(sf::st_as_sfc(sf::st_bbox(sh)), add = TRUE)

sh |> 
  sf::st_bbox() |> 
  sf::st_as_sfc() |> 
  rgee::sf_as_ee() -> roi

download.ntl = \(t){
  ntl$filter(ee$Filter$calendarRange(t,t,"year"))$
    filterBounds(roi)$
    mean()$
    clip(roi)$
    rename(paste0('ntl',t)) -> ntl_time
  ee_as_rast(
    ntl_time,
    region = roi,
    dsn = paste0("./cases/ntl/ntl",t,".tif"),
    scale = 500
  )
}

2000:2024 |> 
  purrr::map(download.ntl) 