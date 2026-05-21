#Topic2: Checking properties of matrix including Definiteness of a matrix
#a)
A=matrix(c(2,3,4,4,5,6,2,3,4),nrow=3,byrow=T);
m=nrow(A);n=ncol(A);
cat('The given A matrix is', "\n");
print(A);
d=det(A);cat('The det of given matrix is',d,"\n");
r=qr(A)$rank;cat('The rank of given matrix is',r,"\n");
if(m==n){cat('The given matrix is square matrix', "\n");
  if(all(A==t(A))==1){
    cat('The given matrix is symmetric matrix', "\n");
  } else{cat('The given matrix is not symmetric matrix', "\n");}
  if(min(A%*%t(A)==diag(c(1,1,1)))==1){
    cat('The given matrix is orthogonal matrix',"\n");
  }else{cat('The given matrix is not orthogonal matrix', "\n");}
  if(min(A==A%*%A)==1){
    cat('The given matrix is idempotent matrix\ n', "\n");
  }else{cat('The given matrix is not idempotent matrix', "\n");}
}else{cat('The given matrix is not square matrix',"\n");}

#Method2: Defining the function
Properties=function(A)
{m=nrow(A);n=ncol(A);
cat('The given A matrix is', "\n");
print(A);
d=det(A);cat('The det of given matrix is',d,"\n");
r=qr(A)$rank;cat('The rank of given matrix is',r,"\n");
if(m==n){cat('The given matrix is square matrix', "\n");
  if(min(A==t(A))==1){
    cat('The given matrix is symmetric matrix', "\n");
  } else{cat('The given matrix is not symmetric matrix', "\n");}
  if(min(A%*%t(A)==diag(c(1,1,1)))){
    cat('The given matrix is orthogonal matrix',"\n");
  }else{cat('The given matrix is not orthogonal matrix', "\n");}
  if(min(A==A^2)){
    cat('The given matrix is idempotent matrix\ n', "\n");
  }else{cat('The given matrix is not idempotent matrix', "\n");}
}else{cat('The given matrix is not square matrix',"\n");}
}
#a)
A=matrix(c(2,3,4,4,5,6,2,3,4),nrow=3,byrow=T)
Properties(A)


# Code to check definiteness

# i) Definiteness of the matrix
e_vals <- eigen(A)$values
cat("\n(i) Definiteness of matrix A: ")
if(all(e_vals > 0)) {
  cat("Positive definite\n")
} else if(all(e_vals >= 0)) {
  cat("Positive semi-definite\n")
} else if(all(e_vals < 0)) {
  cat("Negative definite\n")
} else if(all(e_vals <= 0)) {
  cat("Negative semi-definite\n")
} else {
  cat("Indefinite\n")
}


# j) Upper triangular part
upper_tri <- A
upper_tri[lower.tri(upper_tri)] <- 0
cat("\n(j) Upper triangular part of A:\n")
print(upper_tri)

# k) Lower triangular part
lower_tri <- A
lower_tri[upper.tri(lower_tri)] <- 0
cat("\n(k) Lower triangular part of A:\n")
print(lower_tri)

# l) Diagonal matrix using diagonal of A
diag_matrix <- diag(diag(A))
cat("\n(l) Diagonal matrix using diagonal of A:\n")
print(diag_matrix)

# m) Eigenvalues of A^2
A2 <- A %*% A
eig_A2 <- eigen(A2)
cat("\n(m) Eigenvalues of A^2:\n")
print(eig_A2$values)



#Que 2
# Initialize a 6x6 matrix with -100
A <- matrix(-100, nrow = 6, ncol = 6)
# a) Set diagonal elements to 4
diag(A) <- 4
print(A)

# b) Set second upper diagonal [i, i+2] to [9, 100, -20, 80]
A[row(A) + 2 == col(A)] <- c(9, 100, -20, 80)
print(A)

# c) Set first upper diagonal [i, i+1] to [-10, 3, 89, 2, -8]
A[row(A) + 1 == col(A)] <- c(-10, 3, 89, 2, -8)
print(A)
# d) Set third upper diagonal [i, i+3] to [5, 6, -9]
A[row(A) + 3 == col(A)] <- c(5, 6, -9)
print(A)
# Set fourth lower diagonal [i, i-4] to [20, -9]
A[row(A) - 4 == col(A)] <- c(20, -9)
print(A)
# e) Overwrite diagonal elements with [4, 4, 4, 0, 0, 0]
diag(A) <- c(4, 4, 4, 0, 0, 0)
print(A)

# Print the matrix
print(A)

