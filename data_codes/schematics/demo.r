x = matrix(c(3,3,3,3,1,3,
             3,3,3,2,1,2,
             3,3,3,1,2,1,
             1,3,2,2,2,2,
             2,2,2,1,1,2,
             1,2,1,1,1,1),
            nrow = 6,
            byrow = TRUE)
x = terra::rast(x)
terra::plot(x)