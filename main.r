data(iris)


species <- levels(iris$Species)
cols <- c("setosa" = "red", "versicolor" = "green", "virginica" = "blue")

#pairs function allows for a scatter plot matrix
pairs(iris[, 1:4], col = cols[as.character(iris$Species)],
      pch = 16, main = "Scatterplot Matrix of IRIS",
      labels = c("Sepal Length", "Sepal Width", "Petal Length", "Petal Width"))
      legend("center", legend = species, col = cols, pch = 16)


#box plots of all data types for each flower classification
      
par(mfrow = c(2, 2)) #to put all boxplots on the same figure
      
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

par(mfrow = c(1, 1)) #reverting

#stuff below is building the histograms to visualize overlap between species

#defining colors for historgrams
species <- levels(iris$Species)
cols <- c("setosa" = "red", "versicolor" = "green", "virginica" = "blue")


#creating histograms with more than 1 dataset on it


par(mfrow = c(1, 2))#splitting the window into a grid to fit multiple graphs 

for (f in c("Petal.Length", "Petal.Width")) {
  #creating the bins for the histogram (0.25 size bins chosen)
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
  se <- sd(x) / sqrt(n) #standard error
  tcrit <- qt(1 - (1 - conf) / 2, df = n - 1)
  
  #combining values into vector for output
  c(n = n, mean = m, sd = sd(x), lower = m - tcrit * se, upper = m + tcrit * se)
}

#run mean_ci once per species, build the table seen in output
ci_table <- t(sapply(species, function(s) mean_ci(iris$Petal.Length[iris$Species == s])))
print(round(ci_table, 4))


#rejection test information function 
two_mean_test <- function(x, y, alpha = 0.05) {
  
  #see writeup for equation used (Welch's t-test)
  nx <- length(x)
  ny <- length(y)
  vx <- var(x) / nx
  vy <- var(y) / ny
  se <- sqrt(vx + vy)
  tstat <- (mean(x) - mean(y)) / se
  df <- (vx + vy)^2 / (vx^2 / (nx - 1) + vy^2 / (ny - 1))
  p <- pt(tstat, df, lower.tail = FALSE)
  crit <- qt(1 - alpha, df)
  
  #output necessary values to console
  list(diff = mean(x) - mean(y), t = tstat, df = df, critical = crit,
       p.value = p, reject = p < alpha)
}


#test 1
test1 <- two_mean_test(iris$Petal.Length[iris$Species == "virginica"],
                       iris$Petal.Length[iris$Species == "versicolor"])

#test 2
test2 <- two_mean_test(iris$Petal.Length[iris$Species == "versicolor"],
                       iris$Petal.Length[iris$Species == "setosa"])

#output results to console
print(test1)
print(test2)





