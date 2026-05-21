#----------------------------------------------------
# Demonstration of maxima and minima of ratio of 2 QFs
#----------------------------------------------------

A = matrix(c(2, 10, -6,10, -14, 10,-6, 10, -7), nrow = 3, byrow = TRUE)
B = matrix(c(6, 3, -1,3, 17, -10,-1, -10, 6), nrow = 3, byrow = TRUE)

# Eigen decomposition of inv(B) %*% A
eig = eigen(solve(B) %*% A)
P = eig$vectors    # eigenvectors
l = eig$values     # eigenvalues

cat("\nEigenvalues of inv(B)*A are:\n")
print(l)

cat("\nEigenvectors are:\n")
print(P)

# Generate random vectors and include eigen vectors
set.seed(123)
n = ncol(A)
Y = matrix(runif(n * 100, min = -809, max = 0), nrow = n)
Y = cbind(Y, P)  

# Compute the ratio of two quadratic forms for each vector
RQ = numeric(ncol(Y))
for (i in 1:ncol(Y)) {
  x = Y[, i]
  x = x / sqrt(sum(x^2))          # normalize
  RQ[i] = as.numeric(t(x) %*% A %*% x / (t(x) %*% B %*% x))
}

# Display results
cat("\nMax (ratio of two QFs) =", max(RQ), "\n")
cat("Min (ratio of two QFs) =", min(RQ), "\n")

# Plot the ratios
plot(RQ,col = "blue",xlab = "Vector index", ylab = "Ratio of two quadratic forms")

# Add reference lines
abline(h = max(RQ)); abline(v=which.max(RQ));
abline(h = min(RQ)); abline(v=which.min(RQ))
