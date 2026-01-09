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
linear_df <- as.data.frame(rmvnorm(50, mean = c(5, 5), sigma = sigma, method = "chol"))
colnames(linear_df) <- c("x", "y")

fitted_line <- lm(formula = y ~ x, data = linear_df)
linear_df$predicted <- predict(fitted_line)
linear_df$residual <- linear_df$y - linear_df$predicted
linear_df$residual_sqr <- linear_df$residual^2
linear_df$delta_x_residual <- linear_df$x - linear_df$residual
linear_df$delta_y_residual <- linear_df$y - linear_df$residual

idx <- order(linear_df$x)[c(10, 20, 30, 40, 50)]

linear_df_sampled <- linear_df[idx, ]

quad_loss_df <- data.frame(x = seq(-2, 2, by = 0.1))


# PLOTS ------------------------------------------------------------------------
  
  p1 <- ggplot(data = linear_df, aes(x=x, y=y)) +
    geom_point() +
    geom_rect(data = linear_df_sampled, mapping = aes(xmin = x, xmax = delta_x_residual, ymin = y, ymax = delta_y_residual, fill = "red"), alpha = .5, color = NA) +
    geom_abline(slope = fitted_line$coefficients[[2]], intercept = fitted_line$coefficients[[1]]) +
    geom_segment(data = linear_df_sampled, aes(xend = x, yend = predicted), color = "red") +
    theme(text = element_text(size = 20L),
          legend.position = "none")
  
  
  p2 <- ggplot(data = quad_loss_df, aes(x = x)) +
    geom_function(fun = L2, color = "black") +
    geom_point(data= linear_df_sampled, aes(x = residual, y = residual_sqr, shape = 21, stroke = 2), size = 3, color = "red") +
    geom_segment(data= linear_df_sampled, aes(x = residual, y = residual_sqr, xend = residual, yend = 0), color = "red") +
    scale_shape_identity() +
    xlab(expression(y-xa)) +
    ylab(expression(2*l(a, z))) +
    theme(text = element_text(size = 20),
          legend.position = "none")
  
  p <- ggarrange(p1, p2, nrow = 1, ncol = 2)
  
  p2_non_lab <- p2 +
    theme(axis.title.x = element_blank(),
          axis.title.y = element_blank(),
          text = element_text(size = 10L))
  
  p
