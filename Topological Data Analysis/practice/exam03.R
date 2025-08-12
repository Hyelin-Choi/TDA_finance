v1 <- seq(1:4)
mat <- matrix(v1)
mat
mat1 <- matrix(v1, nrow=2)
mat1
mat2 <- matrix(v1, nrow=2, byrow=T)
mat2

mat2[1,2]
mat2[2,2]

mat2[1:2,1]
mat2[2,1:2]
