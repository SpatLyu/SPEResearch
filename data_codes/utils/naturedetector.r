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

gen_pat_matrix = \(px,py) {
  ps = unique(c(px,py))
  ps = sort(unique(c(ps,sapply(ps,get_opposite_pat,USE.NAMES = FALSE))))
  ps = ps[which(!is.na(ps))]
  pt = matrix(NA,
              nrow = length(ps),
              ncol = length(ps),
              dimnames = list(ps,ps))
  for (i in seq_along(px)) {
    if (is.na(px[i]) || is.na(py[i])) next;

    if (is.na(pt[px[i],py[i]])) {
      pt[px[i],py[i]] = 1
    } else {
      pt[px[i],py[i]] = pt[px[i],py[i]] + 1
    }
  }
  return(pt)
}

mean_off_diagonals = \(mat) {
  n_row = nrow(mat)
  n_col = ncol(mat)
  rows = row(mat)
  cols = col(mat)
  on_main = rows == cols
  on_anti = rows + cols == n_col + 1
  off_elements = mat[!(on_main | on_anti)]
  return(mean(off_elements, na.rm = TRUE))
}

detect_nature_global = \(px,py){
  pat = gen_pat_matrix(px,py)
  n_row = nrow(pat)
  n_col = ncol(pat)
  rows = row(pat)
  cols = col(pat)
  on_main = rows == cols
  on_anti = rows + cols == n_col + 1
  off_elements = !(on_main | on_anti)
  pos = ifelse(any(!is.na(pat[on_main])),mean(pat[on_main],na.rm = TRUE),0)
  neg = ifelse(any(!is.na(pat[on_anti])),mean(pat[on_anti],na.rm = TRUE),0)
  dark = ifelse(any(!is.na(pat[off_elements])),mean(pat[off_elements],na.rm = TRUE),0)
  return(list("pos" = pos, "neg" = neg, "dark" = dark))
}