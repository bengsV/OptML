library(ggplot2)

# Define a function that returns the points on the L_1-ball
l1_ball_points <- function(n_points = 1000) {
  theta <- seq(0, 2 * pi, length.out = n_points)
  x <- cos(theta)
  y <- sin(theta)
  r <- abs(x) + abs(y)
  data.frame(x = x / r, y = y / r)
}

# Generate points on the L_1-ball
points <- l1_ball_points()

# Create a ggplot object to plot the L_1-ball
ggplot(points, aes(x, y)) +
  geom_point(size = 0.5) +
  geom_path() +
  xlab(expression(theta[1])) +
  ylab(expression(theta[2])) +
  xlim(-1.2, 1.2) +
  ylim(-1.2, 1.2) +
  theme(aspect.ratio = 0.8) +
  ggtitle(expression(paste(L[1],"-ball")))+
  geom_point(aes(x = 0, y = 1), color = "blue") +
  geom_point(aes(x = 1, y = 0), color = "blue") + 
  geom_point(aes(x = -1, y = 0), color = "blue") + 
  geom_point(aes(x = 0, y = -1), color = "blue") 
  
