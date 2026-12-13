#Install Packages 
install.packages(c("RKaggle", "cluster", "factoextra", "tidyverse"))

#Load them
library(RKaggle)
library(cluster)
library(factoextra)
library(tidyverse)

# Download and read the "customer-segmentation-tutorial-in-python" dataset from Kaggle
raw <- RKaggle::get_dataset("vjchoudhary7/customer-segmentation-tutorial-in-python")

# Check the data
raw


#1 — Frame and prepare the data

# Structure and descriptive statistics
glimpse(raw)
summary(raw)

# Missing values and duplicate rows
colSums(is.na(raw))
sum(duplicated(raw))

# Shorter variable names, and gender as a factor
customers <- raw %>%
  rename(id       = CustomerID,
         gender   = Gender,
         age      = Age,
         income   = `Annual Income (k$)`,
         spending = `Spending Score (1-100)`) %>%
  mutate(gender = factor(gender))

# How many customers of each gender?
table(customers$gender)


#2 — Distance and Scaling

# Means and standard deviations of the numeric variables
customers %>%
  summarise(across(c(age, income, spending), list(mean = mean, sd = sd)))

# Scatter plot of income against spending score
ggplot(customers, aes(x = income, y = spending)) +
  geom_point(alpha = 0.7) +
  labs(x = "Annual income (k$)", y = "Spending score (1-100)") +
  theme_minimal()


# Scale the two clustering variables
seg_vars <- customers %>% select(income, spending)
seg_scaled <- scale(seg_vars)

# Check: means should be 0 and standard deviations 1
round(colMeans(seg_scaled), 2)
round(apply(seg_scaled, 2, sd), 2)

# Distances between the first four customers, before and after scaling
dist(seg_vars[1:4, ])
dist(seg_scaled[1:4, ])


#3 — Hierarchical Clustering

# Distance matrix and hierarchical clustering with Ward's method
d <- dist(seg_scaled)
hc <- hclust(d, method = "ward.D2")

# Dendrogram, coloured into 5 clusters
fviz_dend(hc, k = 5, show_labels = FALSE, rect = TRUE)

# Heights of the last ten merges
tail(hc$height, 10)

# Cut the tree into 5 clusters
customers$hc_cluster <- cutree(hc, k = 5)
table(customers$hc_cluster)

# Compare linkage methods: cluster sizes for 5 clusters
hc_complete <- hclust(d, method = "complete")
hc_single   <- hclust(d, method = "single")
table(cutree(hc_complete, k = 5))
table(cutree(hc_single, k = 5))


# 4 — k-Means Clustering

# Elbow method
set.seed(123)
fviz_nbclust(seg_scaled, kmeans, method = "wss", k.max = 10, nstart = 25)

# Silhouette method
set.seed(123)
fviz_nbclust(seg_scaled, kmeans, method = "silhouette", k.max = 10, nstart = 25)

# Fit k-means with 5 clusters
set.seed(123)
km <- kmeans(seg_scaled, centers = 5, nstart = 25)

# Cluster sizes, centres (scaled units) and sums of squares
km$size
round(km$centers, 2)
km$tot.withinss
round(km$betweenss / km$totss, 3)

# Plot the clusters
fviz_cluster(km, data = seg_scaled, geom = "point", ellipse.type = "convex") +
  theme_minimal()


#5 — Profiling and Naming the Segments

# Add the k-means cluster to the data
customers$km_cluster <- factor(km$cluster)

# Profile each cluster in the original units
profile <- customers %>%
  group_by(km_cluster) %>%
  summarise(n = n(),
            income = mean(income),
            spending = mean(spending),
            age = mean(age),
            pct_female = mean(gender == "Female") * 100) %>%
  mutate(across(where(is.numeric), ~ round(.x, 1)))
profile

# Scatter plot coloured by segment
ggplot(customers, aes(x = income, y = spending, colour = km_cluster)) +
  geom_point(size = 2, alpha = 0.8) +
  labs(x = "Annual income (k$)", y = "Spending score (1-100)",
       colour = "Segment") +
  theme_minimal()

# Do hierarchical clustering and k-means agree?
table(hierarchical = customers$hc_cluster, kmeans = customers$km_cluster)


#6 — Quality and Stability

# Silhouette values for every customer
sil <- silhouette(km$cluster, d)
summary(sil)$avg.width
summary(sil)$clus.avg.widths

# Silhouette plot
fviz_silhouette(sil) + theme_minimal()

# How many customers have a negative silhouette?
sum(sil[, "sil_width"] < 0)

# Stability check: rerun with a different seed
set.seed(2024)
km_2 <- kmeans(seg_scaled, centers = 5, nstart = 25)
table(first = km$cluster, second = km_2$cluster)

# What happens with only one random start?
set.seed(1)
km_one <- kmeans(seg_scaled, centers = 5, nstart = 1)
km_one$tot.withinss
km$tot.withinss


#7 — Combining PCA and Clustering

# Three variables: age, income and spending
seg3_scaled <- scale(customers %>% select(age, income, spending))

# PCA on the three scaled variables
pca <- prcomp(seg3_scaled)
summary(pca)
round(pca$rotation, 2)

# Keep the first two components
scores <- pca$x[, 1:2]

# How many clusters?
set.seed(123)
fviz_nbclust(scores, kmeans, method = "silhouette", k.max = 10, nstart = 25)

# Fit k-means on the component scores
set.seed(123)
km_pca <- kmeans(scores, centers = 4, nstart = 25)
fviz_cluster(km_pca, data = scores, geom = "point", ellipse.type = "convex") +
  theme_minimal()

# Profile the new segments in the original units
customers %>%
  mutate(pca_cluster = factor(km_pca$cluster)) %>%
  group_by(pca_cluster) %>%
  summarise(n = n(),
            age = round(mean(age), 1),
            income = round(mean(income), 1),
            spending = round(mean(spending), 1))


#8 — Making a Business Decision

# Business assumptions: change these to see how the decision changes
budget <- 1000
cost_per_customer <- 15

# Cost of contacting every customer in each segment
campaign <- profile %>%
  select(km_cluster, n, income, spending) %>%
  mutate(cost = n * cost_per_customer)
campaign




