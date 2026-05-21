# QUE 3
#------------------------------------------------------------------
# Gram-Schmidt Orthogonalization of vectors (columns of the matrix)
#------------------------------------------------------------------
v1 <- c(1, 1, 1, 1)
v2 <- c(1, 0, 0, 0)
v3 <- c(0, 1, 0, 0)
v4 <- c(0, 0, 1, 0)


# Combine the vectors into a matrix
X <- cbind(v1, v2, v3, v4)
m <- nrow(X)
n <- ncol(X)

# Initialize a null matrix for orthonormal vectors
Z <- matrix(0, m, n)

# Orthonormalize the first vector
Z[, 1] <- X[, 1] / sqrt(sum(X[, 1]^2))

# Gram-Schmidt process
for (i in 2:n) {
  vi <- X[, i]  # Start with the i-th original vector
  for (j in 1:(i-1)) {
    vi <- vi - (sum(X[, i] * Z[, j]) / sum(Z[, j]^2)) * Z[, j]  # Subtract projections
  }
  # Normalize the orthogonalized vector
  Z[, i] <- vi / sqrt(sum(vi^2))
}

#-----------------------------------------------------------------
# Print the original and orthonormalized vectors and verifZ
#-----------------------------------------------------------------
cat("The original vectors are:\n")
print(X)

cat("The orthonormalized vectors are:\n")
print(Z)

cat("Verification (Z * Z^T):\n")
print(Z %*% t(Z))

#-----------------------------------------------------
#OR
#-----------------------------------------------------

# Define the given basis vectors as columns of a matrix
A <- matrix(c(2, 3, 0,   # vector 1
              6, 1, 0,   # vector 2
              0, 2, 4),  # vector 3
            nrow = 3, byrow = FALSE)

# Function to perform Gram-Schmidt orthogonalization
gram_schmidt <- function(A) {
  n <- ncol(A)  # number of vectors
  m <- nrow(A)  # dimension of each vector
  Z <- matrix(0, m, n)  # matrix to store orthogonal vectors
  
  for (i in 1:n) {
    vi <- A[, i]
    if (i > 1) {
      for (j in 1:(i - 1)) {
        vi <- vi - (sum(A[, i] * Z[, j]) / sum(Z[, j]^2)) * Z[, j]
      }
    }
    Z[, i] <- vi
  }
  return(Z)
}

# Step 1: Get orthogonal vectors
Z <- gram_schmidt(A)

# Step 2: Normalize each vector to get orthonormal basis
E <- apply(Z, 2, function(x) x / sqrt(sum(x^2)))

# Print results
cat("Orthogonal vectors (Z):\n")
print(Z)

cat("\nOrthonormal basis (E):\n")
print(E)

# Optional: Verify orthonormality
cat("\n Dot products between orthonormal vectors (should be 0):\n")
print(t(E) %*% E)


#----------------------------------------
# QUE 4
#----------------------------------------
x <- c(2, 3, 0, 4)  # Replace with any R^n vector

# Compute H
H <- diag(length(x)) - 2 * (x %*% t(x)) / sum(x^2)

# Check if H is orthogonal: H' * H = I
t(H) %*% H


#----------------------------------------
# QUE 5
#----------------------------------------
# Define the vectors as columns of a matrix
A=matrix(c(2,3,-1,4,6,-2,1,0,-2,-1,1,3),nrow = 3,byrow = F)

# Check rank to see linear dependence
rankA <- qr(A)$rank
cat("Rank of A:", rankA, "\n")

# Maximal linearly independent subset
B <- A[, qr(A)$pivot[1:rankA]]
B

# Vector in R^3
x <- c(1, 2, 1)

# Initialize residual as x
residual <- x

# Compute residual using inner product formula
for (j in 1:ncol(B)) {
  b <- B[, j]
  projection_coeff <- sum(x * b) / sum(b * b)   # <x, b>/<b, b>
  residual <- residual - projection_coeff * b
}
cat("Residuals wrt B: \n" ,residual)


