#install.packages("xlsx")
install.packages("rJava")
library(rJava)
library(xlsx)

setwd("C:\\Users\\bengs\\LRZ Sync+Share\\Lehre\\OptML_SS23\\My_lecture_notes\\Code")
table <- read.csv("weight-height.csv")

table_sub <- table[1:10,]

set.seed(123)

x = runif(10,60,80)
y = 2.5*x+rnorm(10,0,sd=4)

my_data <- data.frame(x = x, y = y)


# Load the ggplot2 library
library(ggplot2)


# Create a scatter plot with ggplot2
my_plot <- ggplot(my_data, aes(x = x, y = y)) +
  geom_point() +
  labs(title = "") + xlab("Weight in kg") + ylab("Height in cm")

# Add a linear regression line to the plot
my_plot + geom_smooth(method = "lm", se = FALSE, color = "red")


# ------------------------------------------------------------------------------
# FIG: QUADRATIC LOSS
# ------------------------------------------------------------------------------

library("ggplot2")
library("mvtnorm")
library("ggpubr")
library("quantreg")
library("dplyr")



# Visualization of all loss functions


library(qrmix)
library(qrmix)
library(quantreg)
library(quantreg)
library(hqreg)
library(bmrm)
library(MASS)


# --- Losses

quant = function(res, q = 0.25){ # res = y - f(x)
  if (res < 0) {
    (1 - q) * (- res)
  } else {
    q*res
  }
}
quant = Vectorize(quant)

L1 = function(res) {
  abs(res)
}

L2 = function(res) {
  (res)^2
}


epsinsensitive = function(res, eps) {
  ifelse(abs(res) > eps, abs(res) - 2, 0)
}


huber = function(res, delta = 0.5) {
  if (abs(res) <= delta) {
    0.5 * (res^2)
  } else {
    delta* abs(res) - 0.5 * (delta^2)
  }
}

log_barrier = function(res, a = 2) {
  
  res2 = abs(res) 
  res2[res2 > a] = Inf
  res2[res2 <= a] = - a^2 * log(1 - (abs(res2[res2 <= a]) / a)^2)
  
  return(res2)
}

# cauchy = function(res, c = 2) {
# 
#   res2 = (res / c)^2 
# 
#   return(2 * res2 / (res2 + 4))
# }

# Confirmed with Bernd: use def from https://www.user.tu-berlin.de/mtoussai/teaching/15-MachineLearning/15-MachineLearning-script.pdf, p. 24

cauchy = function(res, c = 2) {
  
  0.5 * c^2 * log((res / c)^2 + 1L)
  
}

# Confirmed with Bernd: use def from https://heartbeat.fritz.ai/5-regression-loss-functions-all-machine-learners-should-know-4fb140e9d4b0

logcosh <- function(res) log(cosh(res))


plotLoss = function(df, losses) {
  
  dfp = do.call(cbind, lapply(losses, function(loss) loss(df$res)))
  colnames(dfp) = names(losses)
  
  dfp = cbind(dfp, df)
  
  dfm = reshape2::melt(dfp, id.vars = c("res"))
  names(dfm) = c("res", "loss", "value")
  
  p = ggplot()
  p = p + geom_point(data = dfm, aes(x = res, y = value, color = loss), size = 0.1)
  p = p + scale_x_continuous(name = expression(y - f(x)))
  p = p + scale_y_continuous(name = expression(L(y,f(x))))
  p = p + guides(colour = guide_legend(override.aes = list(size=3)))
  p = p + theme(plot.title = element_blank())
  
  return(p)
}





theme_set(theme_minimal())

set.seed(1)

# DATA -------------------------------------------------------------------------

sigma <- matrix(c(1, 0.7, 0.7, 1), nrow = 2)
#my_data <- as.data.frame(rmvnorm(50, mean = c(5, 5), sigma = sigma, method = "chol"))
#colnames(my_data) <- c("x", "y")

fitted_line <- lm(formula = y ~ x, data = my_data)
my_data$predicted <- predict(fitted_line)
my_data$residual <- my_data$y - my_data$predicted
my_data$residual_sqr <- my_data$residual^2
my_data$delta_x_residual <- my_data$x - my_data$residual
my_data$delta_y_residual <- my_data$y - my_data$residual

idx <- order(my_data$x)[c(2, 4, 6, 8, 10)]

my_data_sampled <- my_data[idx, ]

quad_loss_df <- data.frame(x = seq(-2, 2, by = 0.1))


# PLOTS ------------------------------------------------------------------------

p1 <- ggplot(data = my_data, aes(x=x, y=y)) +
  geom_point() +
  geom_rect(data = my_data_sampled, mapping = aes(xmin = x, xmax = delta_x_residual, ymin = y, ymax = delta_y_residual, fill = "red"), alpha = .5, color = NA) +
  geom_abline(slope = fitted_line$coefficients[[2]], intercept = fitted_line$coefficients[[1]]) +
  geom_segment(data = my_data_sampled, aes(xend = x, yend = predicted), color = "red") +
  xlab("x (Weight in kg)") + ylab("y (Height in cm)") +
  theme(text = element_text(size = 20L),
        legend.position = "none")


p2 <- ggplot(data = quad_loss_df, aes(x = x)) +
  geom_function(fun = L2, color = "black") +
  geom_point(data= my_data_sampled, aes(x = residual, y = residual_sqr, shape = 21, stroke = 2), size = 3, color = "red") +
  geom_segment(data= my_data_sampled, aes(x = residual, y = residual_sqr, xend = residual, yend = 0), color = "red") +
  scale_shape_identity() +
  xlab(expression(y-h(x))) +
  ylab(expression(2*L(h(x), y))) +
  theme(text = element_text(size = 20),
        legend.position = "none")

p <- ggarrange(p1, p2, nrow = 1, ncol = 2)

p2_non_lab <- p2 +
  theme(axis.title.x = element_blank(),
        axis.title.y = element_blank(),
        text = element_text(size = 10L))

p



