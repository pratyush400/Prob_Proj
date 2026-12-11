data(iris)

# Visualize the data set using pairs of features
speciesID <- as.numeric(as.factor(iris$Species))
plot(iris$Sepal.Length, iris$Sepal.Width,
     pch=speciesID,
     col=speciesID,
     xlab="Sepal.Length",
     ylab="Sepal.Width",
     #xlim=c(4,10),
     #ylim=c(0,5),
     main="Sepal length vs width IRIS DATA")

pairs(iris[, 1:4], col = speciesID,
      pch = 16, main = "Scatterplot Matrix of IRIS")
