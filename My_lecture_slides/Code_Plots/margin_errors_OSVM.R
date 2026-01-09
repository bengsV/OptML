library(ggplot2)
library(ggforce)
library(gridExtra)


set.seed(123)
data = data.frame(
  x1 = c(0.5, 1,  2  , 2.5,  2, 2.5, 3,    3.5 ) ,
  x2 = c(3,   1.8,  1.5, 0.25, 4, 3,   2.75, 2  ),
  y = as.factor(  sample(c(rep(-1,4),rep(1,4)),size=8,replace=F))
)

rownames(data) <-  seq(1:8)


p3 = ggplot(data = data, aes(x1, x2, y, label = rownames(data))) + 
  geom_abline(slope=1,intercept = 0) +
  geom_abline(slope=1,intercept = -1, linetype = 2) +
  geom_abline(slope=1,intercept = 1, linetype = 2) +
  geom_segment(aes(x = 2, y = 2, xend = (2-1), yend = 2+1 ),
               arrow = arrow(length = unit(0.5, "cm")),color= "blue") + 
  geom_point(aes(x = x1, y = x2, shape = y, color = y), size = 7)  + 
  theme_minimal() + xlim(0,4) + ylim(0, 4.5) + 
  theme(legend.position = "none") + coord_fixed() +
  geom_text()

p3




set.seed(123)
data = data.frame(
  x1 = c(runif(10,0.2,2), runif(10,1.9,4) ) ,
  x2 = c(runif(10,2,4),   runif(10,0,1.7) ),
  y = as.factor(  (c(rep(+1,10),rep(-1,10))))
)

rownames(data) <-  seq(1:20)


p4 = ggplot(data = data, aes(x1, x2, y, label = rownames(data))) + 
  geom_abline(slope=1,intercept = 0) +
  geom_abline(slope=1,intercept = -1, linetype = 2) +
  geom_abline(slope=1,intercept = 1, linetype = 2) +
  geom_segment(aes(x = 2, y = 2, xend = (2-1), yend = 2+1 ),
               arrow = arrow(length = unit(0.5, "cm")),color= "blue") + 
  geom_point(aes(x = x1, y = x2, shape = y, color = y), size = 7)  + 
  theme_minimal() + xlim(0,4) + ylim(0, 4.5) + 
  theme(legend.position = "none") + coord_fixed() +
  geom_text()

p4

