library(ggplot2)
library(reshape2)
library(gridExtra)


foo <- function(x, y) {
  0.01 * (x - 2.5)^2 + 2 * (y - 2.5)^2
}
 

x <- seq(-12.5, 17.5, by = 0.05)
y <- seq(-2.5, 7.5, by = 0.05)


df <- expand.grid(x = x, y = y)
df$z <- with(df, foo(x, y))

plot_foo <-  ggplot(df, aes(x = x, y = y, z = z)) +
  geom_contour(binwidth = 1) +   
  xlab(expression(theta[1])) +
  ylab(expression(theta[2])) +
  theme_bw()

plot_foo


foo <- function(x, y) {
  2 * (x - 2.5)^2 + 2 * (y - 2.5)^2
}

x <- seq(-2.5, 7.5, by = 0.1)
y <- seq(-2.5, 7.5, by = 0.1)

df <- expand.grid(x = x, y = y)
df$z <- with(df, foo(x, y))

plot_foo2 <- ggplot(df, aes(x = x, y = y, z = z)) +
  geom_contour() +  
  xlab(expression(theta[1])) +
  ylab(expression(theta[2])) +
  theme_bw()

plot_foo2

grid.arrange(plot_foo, plot_foo2, nrow = 1)
