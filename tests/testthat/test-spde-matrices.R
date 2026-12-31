# The SPDE matrices come from fmesher; check them against their definitions.

test_that(".spde_matrices returns the alpha = 2 finite-element matrices", {
  mesh <- build_mesh(terra::crds(make_test_raster()),
                     mesh.args = list(cutoff = 0.03, max.edge = c(0.06, 0.2)))
  m <- .spde_matrices(mesh)
  expect_named(m, c("M0", "M1", "M2"))
  for (x in m) expect_s4_class(x, "dgTMatrix")       # the class TMB reads

  M0 <- as.matrix(m$M0); M1 <- as.matrix(m$M1); M2 <- as.matrix(m$M2)

  # M0: lumped mass matrix, which is diagonal and sums to the mesh area
  tri <- mesh$graph$tv
  xy  <- mesh$loc
  e1  <- xy[tri[, 2], 1:2] - xy[tri[, 1], 1:2]
  e2  <- xy[tri[, 3], 1:2] - xy[tri[, 1], 1:2]
  area <- sum(abs(e1[, 1] * e2[, 2] - e1[, 2] * e2[, 1])) / 2
  expect_equal(sum(M0), area)
  expect_equal(M0, diag(diag(M0)), ignore_attr = TRUE)

  # M1: stiffness matrix, so constants are in its null space; M2 = M1 M0^-1 M1
  expect_equal(max(abs(rowSums(M1))), 0, tolerance = 1e-8)
  expect_equal(M2, M1 %*% diag(1 / diag(M0)) %*% M1, ignore_attr = TRUE)
})

test_that("the projection matrix interpolates linearly inside the mesh", {
  xy   <- terra::crds(make_test_raster())
  mesh <- build_mesh(xy, mesh.args = list(cutoff = 0.03, max.edge = c(0.06, 0.2)))
  A    <- fmesher::fm_basis(mesh, loc = xy)
  expect_equal(as.vector(A %*% mesh$loc[, 1]), unname(xy[, 1]))
  expect_equal(as.vector(A %*% rep(1, nrow(mesh$loc))), rep(1, nrow(xy)))
})
