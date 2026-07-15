bi_l_statistic = \(x, y, listw){
  xl = spdep::lag.listw(listw, x)
  yl = spdep::lag.listw(listw, x)
  xbar = mean(x, na.rm = TRUE)
  ybar = mean(y, na.rm = TRUE)
  L_xy = sum((xl - xbar) * (yl - ybar)) / sqrt(sum((x - xbar)^2) * sum((y - ybar)^2))
  return(L_xy)
}
