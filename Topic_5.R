# Que 1
# Function to check if given vectors form a basis of R^3
is_basis <- function(mat) {
  qr(mat)$rank == ncol(mat)   # full rank check
}

# If the Rank = Number of vectors => They are linearly independent.
# If the Rank = dimension of vector space => They are suppose to span.

# Matrices
A_b <- matrix(c(1,0,1,
                1,1,0,
                1,2,1), nrow=3)

A_c <- matrix(c(1,0,1,
                0,1,2,
                1,1,1), nrow=3)

# Check if basis
cat("Set (b) is a basis of R^3:", is_basis(A_b), "\n")
cat("Set (c) is a basis of R^3:", is_basis(A_c), "\n")

# Original and new sets
x1 <- c(1,0,1); x2 <- c(0,1,0); x3 <- c(0,0,1)
B_new <- cbind(x1, x1+x2, x1+x2+x3)

cat("New set is a basis of R^3:", is_basis(B_new), "\n")

# The pivot function in qr command provide the independent vectors.
qr(A_c)$pivot

# Que 2

# Define the vectors as columns of a matrix
# A = matrix(c(1,4,2,9,
#               5,2,3,-5,
#               3,-5,-1,-25,
#               6,5,5,6,
#               -3,7,8,2),
#             nrow = 4, byrow = FALSE)

A = matrix(c(1,2,3,
              2,4,6,
              3,6,9),
            nrow = 3, byrow = TRUE)
print("Matrix A:")
print(A)

# Rank of A
rankA = qr(A)$rank
cat("Rank of A:", rankA, "\n")

# Null space to get dependence relation
library(MASS)
ns = Null(A)

cat("Null space (basis vectors):\n")
print(ns)

if (ncol(ns) > 0) {
  cat("\n=> The set A is linearly dependent.\n")
  cat("One linear dependence relation is given by coefficients:\n")
  print(ns[,1])
}
