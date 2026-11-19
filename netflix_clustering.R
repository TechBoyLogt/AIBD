install.packages('factoextra')
install.packages('cluster')
library(factoextra)
library(cluster)

df <- read.csv('Netflix_reviews.csv')
df <- na.omit(df)
df<- scale(df)
head(df)

fviz_nbclust(df, kmeans, method = "wss") +
  geom_vline(xintercept = 4, linetype = 2)

#plotting the data
ggplot(df, aes(x = Horror, y = Comedy)) +
  geom_point(alpha = 0.6, colour = "steelblue") +
  labs(title = "Horror vs Comedy",
       x = "Horror rating", y = "Comedy rating") +
  theme_minimal()
  
# Creating the mean cluster
kmeans.re <- kmeans(df, centers = 3, nstart = 20)
kmeans.re


fviz_cluster(kmeans.re, data = df, 
             main = "K-Means Clusters", 
             xlab = "Horror", 
             ylab = "Romcom")

