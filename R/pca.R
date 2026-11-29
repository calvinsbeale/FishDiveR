# Principal component analysis, giving the same results, in the same form, as
# FactoMineR::PCA() (Le, Josse & Husson 2008), which pca_results() used before.
# Variables are centred, and with scale.unit = TRUE scaled by their standard
# deviation (dividing by n, not n - 1). Each component's sign is set so that
# its loadings sum to a positive number, as in FactoMineR.
#
# X: data frame of numeric variables, one row per day
# ncp: number of components to keep (at most rows - 1 and columns)
#
# Returns a list of class "PCA" with:
#   eig: eigenvalue, percentage of variance and cumulative percentage of
#     variance of each component kept
#   var: coord (loadings), cor, cos2 and contrib (%) of each variable
#   ind: coord (scores), cos2, contrib (%) and dist of each row
#   svd: vs (singular values), U and V
#   call: the data (X), weights, centre, ecart.type (standard deviations),
#     scale.unit and ncp
#' @noRd
run_pca <- function(X, scale.unit = TRUE, ncp = 5) {
  X <- as.data.frame(X)
  if (anyNA(X)) {
    warning("Missing values are replaced by the mean of their variable.")
    X[] <- lapply(X, function(col) {
      col[is.na(col)] <- mean(col, na.rm = TRUE)
      col
    })
  }
  Z <- as.matrix(X)
  n <- nrow(Z)
  p <- ncol(Z)
  ncp <- min(ncp, n - 1, p)
  row.w <- rep(1 / n, n)
  col.w <- rep(1, p)

  centre <- drop(crossprod(row.w, Z))
  Z <- t(t(Z) - centre)
  if (scale.unit) {
    ecart.type <- drop(sqrt(crossprod(row.w, Z^2)))
    ecart.type[ecart.type <= 1e-16] <- 1
    Z <- t(t(Z) / ecart.type)
  } else {
    ecart.type <- rep(1, p)
  }
  dist2.ind <- drop(Z^2 %*% col.w)
  dist2.var <- colSums(Z * (row.w * Z))

  # Singular value decomposition of the weighted table, from the eigen
  # decomposition of its smaller cross-product (faster than svd() for the
  # first components of a large table)
  W <- Z * sqrt(row.w)
  if (p <= n) {
    e <- eigen(crossprod(W), symmetric = TRUE)
    vs <- sqrt(pmax(e$values[seq_len(ncp)], 0))
    V <- e$vectors[, seq_len(ncp), drop = FALSE]
    U <- t(t(W %*% V) / vs)
  } else {
    e <- eigen(tcrossprod(W), symmetric = TRUE)
    vs <- sqrt(pmax(e$values[seq_len(ncp)], 0))
    U <- e$vectors[, seq_len(ncp), drop = FALSE]
    V <- t(t(crossprod(W, U)) / vs)
  }
  mult <- sign(colSums(V))
  mult[mult == 0] <- 1
  U <- t(t(U) * mult) / sqrt(row.w)
  V <- t(t(V) * mult)

  eig <- vs^2
  dims <- paste("Dim", seq_len(ncp), sep = ".")
  vp <- cbind(
    eigenvalue = eig,
    `percentage of variance` = eig / drop(row.w %*% (Z^2 %*% col.w)) * 100
  )
  vp <- cbind(vp, `cumulative percentage of variance` = cumsum(vp[, "percentage of variance"]))
  rownames(vp) <- paste("comp", seq_len(ncp))

  coord.var <- t(t(V) * sqrt(eig))
  cor.var <- coord.var / sqrt(dist2.var)
  dimnames(coord.var) <- dimnames(cor.var) <- list(colnames(X), dims)
  coord.ind <- t(t(U) * sqrt(eig))
  dimnames(coord.ind) <- list(rownames(X), dims)
  names(dist2.ind) <- rownames(X)

  res <- list(
    eig = vp,
    var = list(
      coord = coord.var,
      cor = cor.var,
      cos2 = cor.var^2,
      contrib = sweep(coord.var^2, 2, eig, "/") * 100
    ),
    ind = list(
      coord = coord.ind,
      cos2 = coord.ind^2 / dist2.ind,
      contrib = t(t(coord.ind^2 * row.w) / eig) * 100,
      dist = sqrt(dist2.ind)
    ),
    svd = list(vs = vs, U = U, V = V),
    call = list(
      row.w = row.w, col.w = col.w, scale.unit = scale.unit, ncp = ncp, centre = centre,
      ecart.type = ecart.type, X = X, row.w.init = rep(1, n)
    )
  )
  class(res) <- c("PCA", "list")
  res
}

# The first ncp components of a run_pca() result, as if run with that ncp
#' @noRd
keep_components <- function(pca, ncp) {
  ncp <- min(ncp, nrow(pca$eig))
  keep <- seq_len(ncp)
  pca$eig <- pca$eig[keep, , drop = FALSE]
  pca$var[c("coord", "cor", "cos2", "contrib")] <- lapply(pca$var[c("coord", "cor", "cos2", "contrib")], function(m) m[, keep, drop = FALSE])
  pca$ind[c("coord", "cos2", "contrib")] <- lapply(pca$ind[c("coord", "cos2", "contrib")], function(m) m[, keep, drop = FALSE])
  pca$svd <- list(vs = pca$svd$vs[keep], U = pca$svd$U[, keep, drop = FALSE], V = pca$svd$V[, keep, drop = FALSE])
  pca$call$ncp <- ncp
  pca
}
