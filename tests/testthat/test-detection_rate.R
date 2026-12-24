# test-detection_rate.R

test_that("detection_rate works", {
  
# 20 samples, 1 feature, with intentional overlap in the middle
df <- data.frame(
  x = c(0.5, 0.8, 1.0, 1.2, 1.5, 2.0, 2.2, 2.5, 2.7, 3.0,
        3.0, 3.2, 3.5, 3.8, 4.0, 4.2, 4.5, 5.0, 5.2, 5.5),
  y = factor(c(0,   0,   0,   0,   0,   1,   0,   0,   1,   0,
        1,   1,   0,   1,   0,   1,   1,   1,   1,   1))
)
# Fit logistic regression
model <- glm(y ~ x, data = df, family = binomial)
# Quick test points
df$prob <- predict(model, type = "response")
df$pred <- factor(ifelse(df$prob >= 0.5, 1, 0))
zz = yardstick::conf_mat(df, truth = y, 
    estimate = pred)
zz
Z = detectionrate(zz)
Z3 = detectionrate(zz, cells = 3)
expect_equal(Z, .35)
expect_equal(Z3, .10)
})
