# spatial block bootstrap permutation
infosp_sbp = \(block, indice, seed = NULL) {
  if (length(block) != length(indice)) {
    stop("Error: 'block' and 'indice' must have the same length.")
  }
  
  if (!is.null(seed)) {
    set.seed(seed)
  }
  
  block = block
  unique_blocks = unique(block)
  n_blocks = length(unique_blocks)
  permuted_block_ids = sample(unique_blocks, size = n_blocks, replace = FALSE)
  permuted_indice = c()
  
  for (i in seq_len(n_blocks)) {
    orig_idx = which(block == permuted_block_ids[i])
    permuted_indice = c(permuted_indice, indice[orig_idx])
  }
  
  return(permuted_indice)
}

# # example
# set.seed(123)
# block = rep(letters[1:5], each = 4)
# indice = 1:20
# permuted = infosp_sbp(block, indice)
# split(permuted, block)
