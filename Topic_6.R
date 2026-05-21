
rm(list = ls())

# Define matrix A and vector b
A = matrix(c(1, 4, 2, 9,
              5, 2, 3, -5,
              3, -5, -1, -25,
              6, 5, 5, 6,
              -3, 7, 8, 2), nrow = 4, byrow = TRUE)

b = c(6, -2, 26, -142)

# Dimensions and rank
r = qr(A)$rank
m = nrow(A)
n = ncol(A)

# Initialize G
G = matrix(0, m, n)

# Select sub matrix B
B = A[1:r, 2:(r+1)]

# Check rank condition and compute generalized inverse
if (qr(B)$rank == qr(A)$rank) {
  G[1:r, 1:r] = t(solve(B))
  G = t(G)
  cat("\nThe g-inverse of the given matrix is:\n")
  print(G)
}

# Generate two random vectors
z1 = runif(n)
x1 = G %*% b + (diag(n) - G %*% A) %*% z1

z2 = runif(n)
x2 = G %*% b + (diag(n) - G %*% A) %*% z2

cat("\nThe solution of the given SOLE (x1) is:\n")
print(x1)

cat("\nThe solution of the given SOLE (x2) is:\n")
print(x2)
