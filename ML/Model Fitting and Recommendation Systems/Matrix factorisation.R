library(dplyr)
library(ggplot2)

# create grade scores for 100 students in 24 subjects based on percentage
# above/below average score
set.seed(1987)
n <- 100
k <- 8
Sigma <- 64  * matrix(c(1, .75, .5, .75, 1, .5, .5, .5, 1), 3, 3) 
m <- MASS::mvrnorm(n, rep(0, 3), Sigma)
m <- m[order(rowMeans(m), decreasing = TRUE),]
y <- m %x% matrix(rep(1, k), nrow = 1) + matrix(rnorm(matrix(n*k*3)), n, k*3)
colnames(y) <- c(paste(rep("Math",k), 1:k, sep="_"),
                 paste(rep("Science",k), 1:k, sep="_"),
                 paste(rep("Arts",k), 1:k, sep="_"))

# visualise scores
my_image <- function(x, zlim = range(x), ...){
  colors = rev(RColorBrewer::brewer.pal(9, "RdBu"))
  cols <- 1:ncol(x)
  rows <- 1:nrow(x)
  image(cols, rows, t(x[rev(rows),,drop=FALSE]), xaxt = "n", yaxt = "n",
        xlab="", ylab="",  col = colors, zlim = zlim, ...)
  abline(h=rows + 0.5, v = cols + 0.5)
  axis(side = 1, cols, colnames(x), las = 2)
}

# correlation between test scores
my_image(cor(y), zlim = c(-1,1))
range(cor(y))
axis(side = 2, 1:ncol(y), rev(colnames(y)), las = 2)

# compute svd of Y
# we decompose Y (N x p) into orthogonal matrices U (N x p), V (p x p)
# and diagonal matrix D (p x p), with values diagonally decreasing
s <- svd(y)
names(s)

# check that svd works
y_svd <- s$u %*% diag(s$d) %*% t(s$v)
max(abs(y - y_svd))

# compute sum of squares of Y and YV (they are equal)
ss_y <- apply(y^2, 2, sum)
ss_yv <- apply((y%*%s$v)^2, 2, sum)
sum(ss_y)
sum(ss_yv)

# plot ss_y and ss_yv against col number
qplot(x = 1:length(ss_y), y = ss_y)
qplot(x = 1:length(ss_yv), y = ss_yv)

# plot root of ss_yv against diagonal entries pf D
qplot(x = s$d, y = sqrt(ss_yv))

# proportion of total variability explained by 1st 3 columns of YV
sum(s$d[1:3] ^ 2) / sum(s$d ^ 2)

# compute UD without any matrix multiplication
identical(s$u %*% diag(s$d), sweep(s$u, 2, s$d, FUN = "*"))
ud <- sweep(s$u, 2, s$d, FUN = "*")

# plot avg score against U1d1,1
avg_score <- apply(y, 1, mean)
qplot(avg_score, ud[, 1])
# U1d1,1 and avg acore of a student are strongly linearly related

# image plot of V
my_image(s$v)

# plot U1, V1 and image of U1d1,1V1^T and compare to image of Y
plot(s$u[,1], ylim = c(-0.25, 0.25))
plot(s$v[,1], ylim = c(-0.25, 0.25))
with(s, my_image((u[, 1, drop=FALSE]*d[1]) %*% t(v[, 1, drop=FALSE])))
my_image(y)
# U1d1,1V1^T comes close to reconstructing the original matrix

# compute difference between approximation and actual data and then compute correlations
resid <- y - with(s,(u[, 1, drop=FALSE]*d[1]) %*% t(v[, 1, drop=FALSE]))
my_image(cor(resid), zlim = c(-1,1))
axis(side = 2, 1:ncol(y), rev(colnames(y)), las = 2)

# make image of U2d2,2V2^T and compare to image of resid
plot(s$u[,2], ylim = c(-0.5, 0.5))
plot(s$v[,2], ylim = c(-0.5, 0.5))
with(s, my_image((u[, 2, drop=FALSE]*d[2]) %*% t(v[, 2, drop=FALSE])))
my_image(resid)
# from plot of s$v[,2] second column is clearly about a student's 
# difference in ability in math/science and arts

# compute new residuals
resid <- y - with(s,sweep(u[, 1:2], 2, d[1:2], FUN="*") %*% t(v[, 1:2]))
my_image(cor(resid), zlim = c(-1,1))
axis(side = 2, 1:ncol(y), rev(colnames(y)), las = 2)

# repeat the above for 3rd column
plot(s$u[,3], ylim = c(-0.5, 0.5))
plot(s$v[,3], ylim = c(-0.5, 0.5))
with(s, my_image((u[, 3, drop=FALSE]*d[3]) %*% t(v[, 3, drop=FALSE])))
my_image(resid)
# from plot of s$v[,3] third column is clearly about a student's 
# difference in ability in math and science

resid <- y - with(s,sweep(u[, 1:3], 2, d[1:3], FUN="*") %*% t(v[, 1:3]))
my_image(cor(resid), zlim = c(-1,1))
axis(side = 2, 1:ncol(y), rev(colnames(y)), las = 2)
# there is no structure in the residuals

# plot images of Y, sum of 1st 3 columns and residuals with same zlim
y_hat <- with(s,sweep(u[, 1:3], 2, d[1:3], FUN="*") %*% t(v[, 1:3]))
my_image(y, zlim = range(y))
my_image(y_hat, zlim = range(y))
my_image(y - y_hat, zlim = range(y))
