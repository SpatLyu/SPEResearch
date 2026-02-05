get_opposite_pat = \(p) {
  if (is.na(p)) return(p)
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
}

for (i in "123") print(i)