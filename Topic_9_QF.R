#Topic : Maxima and minima of the quadractic form
#Q1
A=matrix(c(1,2,-3,2, 9, -2,-3, -2, 15),nrow=3); r=100;
m=nrow(A); n=ncol(A);
l=eigen(A)$values; P=eigen(A)$vectors;
cat("Eigen values of A are", "\n", l);
Q=rep(0, 100);
x=matrix(runif(n*r,0, 1),nrow=n, ncol=r);
x=cbind(x, P);
for (i in 1:(r+n))
{
  x[, i] = x[, i]/sqrt(sum(x[, i]^2));
  Q[i]=as.numeric(t(x[, i])%*%A%*%(x[, i]));
}
plot(1:103, Q, xlab = "x", ylab="Quadractic form", col=1:103);
abline(h=max(Q)); abline(v=which.max(Q));
abline(h=min(Q)); abline(v=which.min(Q))
cat("Observed min Q:", min(Q), "Observed max Q:", max(Q), "\n")
cat("Theoretical min eigenval:", min(l), "theoretical max eigenval:", max(l), "\n")


# Algebraic multiplicity = frequency of each eigenvalue
algebraic_mult <- table(round(l, 4))
cat("\nAlgebraic multiplicity of each eigenvalue:\n")
print(algebraic_mult)

# Geometric multiplicity: n - rank(A - lambda*I)
geom_mult <- function(A, lambda) nrow(A) - qr(A - lambda * diag(nrow(A)))$rank
# Apply to all eigenvalues
sapply(l, function(lam) geom_mult(A, lam))












