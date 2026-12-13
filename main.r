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

pairs(iris[, 1:4], col = speciesID,
      pch = 16, main = "Scatterplot Matrix of IRIS")


species <- levels(iris$Species)
cols <- c("setosa" = "tomato", "versicolor" = "seagreen", "virginica" = "steelblue")

par(mfrow = c(2, 2))
for (f in c("Petal.Length", "Petal.Width")) {
  brks <- seq(floor(min(iris[[f]])), ceiling(max(iris[[f]])), by = 0.25)
  hist(iris[[f]], breaks = brks, col = "grey80", xlab = f,
       main = paste("Histogram of", f, "(all species)"))
  plot(NULL, xlim = range(brks), xaxs = "i", ylim = c(0, 30),
       xlab = f, ylab = "Frequency", main = paste(f, "by species"))
  for (s in species) {
    h <- hist(iris[[f]][iris$Species == s], breaks = brks, plot = FALSE)
    rect(h$breaks[-length(h$breaks)], 0, h$breaks[-1], h$counts,
         col = adjustcolor(cols[s], 0.5), border = cols[s])
  }
  legend("topright", legend = species, fill = adjustcolor(cols, 0.5), border = cols)
}
par(mfrow = c(1, 1))

mean_ci <- function(x, conf = 0.95) {
  n <- length(x)
  m <- mean(x)
  se <- sd(x) / sqrt(n)
  tcrit <- qt(1 - (1 - conf) / 2, df = n - 1)
  c(n = n, mean = m, sd = sd(x), lower = m - tcrit * se, upper = m + tcrit * se)
}

ci_table <- t(sapply(species, function(s) mean_ci(iris$Petal.Length[iris$Species == s])))
print(round(ci_table, 4))

two_mean_test <- function(x, y, alternative = c("greater", "less", "two.sided"),
                          alpha = 0.05) {
  alternative <- match.arg(alternative)
  nx <- length(x)
  ny <- length(y)
  vx <- var(x) / nx
  vy <- var(y) / ny
  se <- sqrt(vx + vy)
  tstat <- (mean(x) - mean(y)) / se
  df <- (vx + vy)^2 / (vx^2 / (nx - 1) + vy^2 / (ny - 1))
  if (alternative == "greater") {
    p <- pt(tstat, df, lower.tail = FALSE)
    crit <- qt(1 - alpha, df)
  } else if (alternative == "less") {
    p <- pt(tstat, df)
    crit <- -qt(1 - alpha, df)
  } else {
    p <- 2 * pt(-abs(tstat), df)
    crit <- qt(1 - alpha / 2, df)
  }
  list(diff = mean(x) - mean(y), t = tstat, df = df, critical = crit,
       p.value = p, reject = p < alpha)
}

vir <- iris$Petal.Length[iris$Species == "virginica"]
ver <- iris$Petal.Length[iris$Species == "versicolor"]
set <- iris$Petal.Length[iris$Species == "setosa"]

test1 <- two_mean_test(vir, ver, "greater")
test2 <- two_mean_test(ver, set, "greater")
print(test1)
print(test2)

stopifnot(isTRUE(all.equal(test1$p.value,
                           t.test(vir, ver, alternative = "greater")$p.value)))
stopifnot(isTRUE(all.equal(test2$p.value,
                           t.test(ver, set, alternative = "greater")$p.value)))





