get_opposite_pat = \(p) {
  if (is.na(p)) return(p);
  opp = vector("character",nchar(p))
  for (i in seq_along(opp)) {
    opp[i] = switch(
      substr(p, i, i),
      "1" = "3",
      "2" = "2",
      "3" = "1"
    )
  }
  return(paste(opp,collapse = ""))
}

gen_pat_matrix = \(px,py){
  ps = unique(c(px,py))
  ps = sort(unique(c(ps,sapply(ps,get_opposite_pat,USE.NAMES = FALSE))))
  ps = ps[which(!is.na(ps))]
  pt = matrix(NA,
              nrow = length(ps),
              ncol = length(ps),
              dimnames = list(ps,ps))
  for (i in seq_along(px)) {
    if (is.na(px) || is.na(py)) next;
    if (is.na(pt[px,py]))
    opp[i] = switch(
      substr(p, i, i),
      "1" = "3",
      "2" = "2",
      "3" = "1"
    )
  }
}

for (i in "123") print(i)