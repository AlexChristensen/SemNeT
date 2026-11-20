# Extracted from test-aspl.R:102

# test -------------------------------------------------------------------------
skip_if_not_installed("igraph")
set.seed(42)
n <- 8
A <- matrix(0, n, n)
A[upper.tri(A)] <- sample(c(0, 0, 0.2, 0.5, 0.8, 1), n * (n - 1) / 2, replace = TRUE)
A <- A + t(A)
diag(A) <- 0
for(i in 1:(n - 1)){

    # Check for missing edge
    if(A[i, i + 1] == 0){

      # Connect nodes
      A[i, i + 1] <- A[i + 1, i] <- 0.5

    }

  }
D_semnet <- distance(A, weighted = TRUE)
