library(ggplot2)

# set seed for reproducibility
set.seed(123)

# generate two groups of data
group1 <- data.frame(x = rnorm(50, mean = 0, sd = 1), y = rnorm(50, mean = 0, sd = 1))
group2 <- data.frame(x = rnorm(50, mean = 5, sd = 1), y = rnorm(50, mean = 5, sd = 1))

# combine data into one dataframe
data <- rbind(group1, group2)

# perform k-means clustering with 2 clusters
kmeans_result <- kmeans(data, centers = 2)

# add cluster labels to data
data$cluster <- factor(kmeans_result$cluster)

# plot data with cluster labels
p1 <- ggplot(data, aes(x = x, y = y, color = cluster)) +
  geom_point() +
  scale_color_manual(values = c("red", "blue")) +
  labs(title = "Example for good clustering", x = "x[1]", y = "x[2]")


# perform k-means clustering with 2 clusters
kmeans_result_temp <- kmeans_result$cluster

# add cluster labels to data
data$cluster <- factor(c(rep(1,25),rep(2,25),rep(1,25),rep(2,25)))

# plot data with cluster labels
p2 <- ggplot(data, aes(x = x, y = y, color = cluster)) +
  geom_point() +
  scale_color_manual(values = c("red", "blue")) +
  labs(title = "Example for bad clustering", x = "x[1]", y = "x[2]")


p <- ggarrange(p1, p2, nrow = 1, ncol = 2)

p2_non_lab <- p2 +
  theme(axis.title.x = element_blank(),
        axis.title.y = element_blank(),
        text = element_text(size = 10L))

p



