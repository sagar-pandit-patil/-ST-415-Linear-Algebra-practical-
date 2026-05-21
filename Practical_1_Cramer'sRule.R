#Cramer's Rule to obtain the solution of equations
# Que 1
# a)
A=matrix(c(2,-1,1,1,1,-3,5,-2,-4),nrow=3,byrow=T)
b=c(-3,17,20);
m=nrow(A);n=ncol(A);
x=rep(0,n)
if(det(A)!=0){
  for (i in 1:n){
    C=A;
    C[,i]=b;
    x[i]=det(C)/det(A);      
  }
  cat('The solution of given S.O.E');
  print(x);
}else{cat(' The system has no solution');return(x);}
#OR
#Defining a function to obtain solution using Cramers rule
Cramer=function(A,b)
{ 
m=nrow(A);n=ncol(A);
x=rep(0,n)
if(det(A)!=0){
  for (i in 1:n){
    C=A;
    C[,i]=b;
    x[i]=det(C)/det(A);
  }
  cat('The solution of given S.O.E');
  print(x)
  return(x);
}else{cat(' The system has no solution');return(x);}
}
# a)
A=matrix(c(2,-1,1,1,1,-3,5,-2,-4),nrow=3,byrow=T)
b=c(-3,17,20);
x=Cramer(A,b)

# Direct Command use to solve S.O.E
#solve(A,b)

# Que 3
# Define blocks
A = matrix(c(1, 2, -2, 3), nrow = 2, byrow = TRUE) # A block
B = matrix(c(5, 2, 0, -4), nrow = 2, byrow = TRUE) # B block
C = matrix(c(1, -1, 0, 1), nrow = 2, byrow = TRUE) # C block
D = matrix(c(0, 2, 4, 2), nrow = 2, byrow = TRUE) # D block

# Compute determinant using block matrix formula
invA = solve(A)
Z = D - C %*% invA %*% B
det_total = det(A) * det(Z)

# Output
cat("Determinant of given matrix A is:", det_total, "\n")
