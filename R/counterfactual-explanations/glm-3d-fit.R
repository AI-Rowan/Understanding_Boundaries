dat <- iris
dat$Y <- as.integer(dat$Species == "versicolor")
dat <- dat[, c("Petal.Length", "Sepal.Width", "Sepal.Length", "Y")]
dat[, c(1, 2)] <- scale(dat[, c(1, 2)], center = TRUE, scale = TRUE)

fit <- glm(Y ~ Petal.Length + Sepal.Width + Sepal.Length, data = dat, family = binomial())

summary(fit)
