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


boxplot(Sepal.Width ~ Species, data = iris,
        main = "Sepal Width data boxplots",
        ylab = "Sepal width (cm)",
        xlab = "Species",
        col = "orange")

boxplot(Sepal.Length ~ Species, data = iris,
        main = "Sepal Length data boxplots",
        ylab = "Sepal Length (cm)",
        xlab = "Species",
        col = "yellow")

boxplot(Petal.Width ~ Species, data = iris,
        main = "Petal Width data boxplots",
        ylab = "Petal Width (cm)",
        xlab = "Species",
        col = "green")

boxplot(Petal.Length ~ Species, data = iris,
        main = "Petal Length data boxplots",
        ylab = "Petal Length (cm)",
        xlab = "Species",
        col = "red")

