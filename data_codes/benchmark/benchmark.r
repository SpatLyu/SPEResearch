library(spdgp)

set.seed(42)

n = 64
listw = spdgp::sim_grid_listw(8, 8)
# simulate error 
u = spdgp::make_error(n, method = "normal")
# simulate x values based on uniform distribution
x = spdgp::make_x(n, method = "uniform")
# create x's according to an intercept and beta value
x_beta = spdgp::make_xb(x, c(1, 5))

# simulate y from error and the x_beta
y = spdgp::sim_sar(u, x_beta, listw, rho = 0.5)