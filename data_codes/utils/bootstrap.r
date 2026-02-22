# spatial block bootstrap permutation
infosp_sbp = \(block, indice, seed = NULL) {
  if (length(block) != length(indice)) {
    stop("Error: 'block' and 'indice' must have the same length.")
  }
  
  if (!is.null(seed)) {
    set.seed(seed)
  }
  
  block = as.factor(block)
  unique_blocks = levels(block)
  n_blocks = length(unique_blocks)
  permuted_indice = rep(NA, length(indice))
  permuted_block_ids = sample(unique_blocks, size = n_blocks, replace = FALSE)
  block_mapping = setNames(permuted_block_ids, unique_blocks)
  
  for (i in seq_along(unique_blocks)) {
    orig_block = unique_blocks[i]
    perm_block = block_mapping[orig_block]
    orig_idx = which(block == orig_block)
    perm_idx = which(block == perm_block)
    permuted_indice[perm_idx] = indice[orig_idx]
  }
  
  return(permuted_indice)
}

# # example
# set.seed(123)
# block = rep(letters[1:5], each = 4)
# indice = 1:20
# permuted = infosp_sbp(block, indice)
# split(permuted, block)
