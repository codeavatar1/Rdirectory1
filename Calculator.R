install.packages('caret', dependencies = TRUE)

library('caret')




sp500 <-2634
vix <- 68
hourlyvix <- vix / (252 * 12) ** 0.5
hrrange <- (sp500 * hourlyvix) / 100
hrrange
min5vix <- vix / (252 * 12 * 12) ** 0.5
min5range <- (sp500 * min5vix) / 100
min5range



pi2r <- 24901
degone <- pi2r / 360
print(degone)
onemin <- pi2r / (24 * 60)
onemin

set.seed(10111)
x = matrix(rnorm(40), 20, 2)
y = rep(c(-1, 1), c(10, 10))
x[y == 1,] = x[y == 1,] + 1
plot(x, col = y + 3, pch = 19)