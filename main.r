data(iris)

# Visualize the data set using pairs of features
speciesID <- as.numeric(as.factor(iris$Species))
pairs(iris[, 1:4], col = speciesID,
      pch = 16, main = "Scatterplot Matrix of IRIS")

boxplot(Sepal.Width ~ Species, data = iris,
        main = "Boxplot of Sepal Width",
        ylab = "Sepal width (cm)",
        xlab = "Species",
        col = "orange")

boxplot(Sepal.Length ~ Species, data = iris,
        main = "Boxplot of Sepal Length",
        ylab = "Sepal Length (cm)",
        xlab = "Species",
        col = "yellow")

boxplot(Petal.Width ~ Species, data = iris,
        main = "Boxplot of Petal Width",
        ylab = "Petal Width (cm)",
        xlab = "Species",
        col = "green")

boxplot(Petal.Length ~ Species, data = iris,
        main = "Boxplot of Petal Length",
        ylab = "Petal Length (cm)",
        xlab = "Species",
        col = "red")




#defining colors for historgrams
species <- levels(iris$Species)
cols <- c("setosa" = "red", "versicolor" = "green", "virginica" = "blue")


#creating histograms with more than 1 dataset on it


par(mfrow = c(1, 2))#splitting the window into a grid to fit multiple graphs 

for (f in c("Petal.Length", "Petal.Width")) {
  #creating the bins for the histogram (0.25 size bins)
  brks <- seq(floor(min(iris[[f]])), ceiling(max(iris[[f]])), by = 0.25)
  
  #create an empty set of axes to add the histogram rectangles to afterwards
  plot(NULL, xlim = range(brks), xaxs = "i", ylim = c(0, 40),
       xlab = paste(f, "(cm)"), ylab = "Frequency",
       main = paste("Histogram of", f, "by species"))
  
  #place the histogram bars on the plot
  for (s in species) {
    h <- hist(iris[[f]][iris$Species == s], breaks = brks, plot = FALSE)
    rect(h$breaks[-length(h$breaks)], 0, h$breaks[-1], h$counts,
         col = adjustcolor(cols[s], 0.5), border = cols[s])
  }
  legend("topright", legend = species, fill = adjustcolor(cols, 0.5), border = cols)
}

par(mfrow = c(1, 1))#returning the window settings to normal 


#confidence interval for the mean
mean_ci <- function(x, conf = 0.95) {
  n <- length(x)
  m <- mean(x)
  se <- sd(x) / sqrt(n)
  tcrit <- qt(1 - (1 - conf) / 2, df = n - 1)
  c(n = n, mean = m, sd = sd(x), lower = m - tcrit * se, upper = m + tcrit * se)
}

ci_table <- t(sapply(species, function(s) mean_ci(iris$Petal.Length[iris$Species == s])))
print(round(ci_table, 4))


#rejection test information function 
two_mean_test <- function(x, y, alpha = 0.05) {
  nx <- length(x)
  ny <- length(y)
  vx <- var(x) / nx
  vy <- var(y) / ny
  se <- sqrt(vx + vy)
  tstat <- (mean(x) - mean(y)) / se
  df <- (vx + vy)^2 / (vx^2 / (nx - 1) + vy^2 / (ny - 1))
  p <- pt(tstat, df, lower.tail = FALSE)
  crit <- qt(1 - alpha, df)
  list(diff = mean(x) - mean(y), t = tstat, df = df, critical = crit,
       p.value = p, reject = p < alpha)
}

#shorthand 
vir <- iris$Petal.Length[iris$Species == "virginica"]
ver <- iris$Petal.Length[iris$Species == "versicolor"]
set <- iris$Petal.Length[iris$Species == "setosa"]


#calling function on the pairs of parameters
test1 <- two_mean_test(vir, ver)
test2 <- two_mean_test(ver, set)
print(test1)
print(test2)






