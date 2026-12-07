# HW 4 Isaac Culler

library(caret)
library(rpart)
library(rpart.plot)
library(randomForest)
library(ggplot2)

# Question 1

# 1a)
flowers <- datasets::iris

# first 6 rows
head(flowers)

# 150 rows and 5 cols
dim(flowers)

# 3 species setosa, versicolor, and virginica with 50 records of each
table(flowers$Species)

# 1b)
set.seed(1400)
train_rows <- createDataPartition(
  flowers$Species, p = 0.80, list = FALSE
)
train_data <- flowers[train_rows, ]
test_data <- flowers[-train_rows, ]
data.frame(training_rows = nrow(train_data),
           test_rows = nrow(test_data))
table(train_data$Species)
table(test_data$Species)

# 1c)

control <- trainControl(method = "none")
set.seed(1401)
tree_fit <- train(
  Species ~ ., data = train_data,
  method = "rpart",
  trControl = control,
  tuneGrid = data.frame(cp = 0.01)
)
tree_fit
rpart.plot(tree_fit$finalModel, extra = 0)


# 1d)

tree_pred <- predict(tree_fit, newdata = test_data)
tree_results <- data.frame(
  observed = test_data$Species,
  predicted = tree_pred
)

# first 6 rows
head(tree_results)
# number of predictions is 30
length(tree_pred)

# 1e)
tree_cm <- confusionMatrix(
  data = tree_pred,
  reference = test_data$Species
)
tree_cm$table

# 1f)
# The first split occurs at Petal.Length = 2.4 cm.
# One terminal node predicts that the flower species is setosa.


# Question 2

# 2a)
set.seed(1402)
forest_25 <- train(
  Species ~ ., data = train_data, method = "rf",
  trControl = control, tuneGrid = data.frame(mtry = 2),
  ntree = 25, importance = TRUE
)
set.seed(1402)
forest_100 <- train(
  Species ~ ., data = train_data, method = "rf",
  trControl = control, tuneGrid = data.frame(mtry = 2),
  ntree = 100, importance = TRUE
)
set.seed(1402)
forest_500 <- train(
  Species ~ ., data = train_data, method = "rf",
  trControl = control, tuneGrid = data.frame(mtry = 2),
  ntree = 500, importance = TRUE
)

forest_500

# 2b)
forest_comparison <- data.frame(
  trees = c(25, 100, 500),
  oob_error = c(
    forest_25$finalModel$err.rate[25, "OOB"],
    forest_100$finalModel$err.rate[100, "OOB"],
    forest_500$finalModel$err.rate[500, "OOB"]
  )
)

ggplot(forest_comparison, aes(trees, oob_error)) +
  geom_line() + geom_point(size = 3) +
  scale_x_continuous(breaks = c(25, 100, 500)) +
  scale_y_continuous(limits = c(0, NA)) +
  labs(x = "Number of trees", y = "OOB error (proportion)",
       title = "Three random forests: same data and mtry") +
  theme_bw()

# 2c)
# All three forest have the lowest OOB error of 0.05. It is a three way
# tie so the error does not increase or decrease  as the trees increase.

# 2d)

oob_curve <- data.frame(
  trees = 1:500,
  oob_error = forest_500$finalModel$err.rate[, "OOB"]
)
ggplot(oob_curve, aes(trees, oob_error)) +
  geom_line() +
  scale_y_continuous(limits = c(0, NA)) +
  labs(x = "Number of trees used so far",
       y = "OOB error (proportion)",
       title = "OOB error as the 500-tree forest grows") +
  theme_bw()

# The OOB error fluctuates a decent amount during the first 100 tree
# but flattens out at around 0.05. This consistent error range starts around
# the 90 to 100 tree range and remains constant up to 500 trees.

# 2e)
forest_importance <- varImp(forest_500)
plot(forest_importance)
# shows petals are more important than sepal


# The measurement with the largest displayed score is Petal.Width which is followed by Petal.Length.
# This tells us that petal measurements are the most important variables for predicting the species
# of a flower in the random forest model.

# 2f)

forest_pred <- predict(forest_500, newdata = test_data)
# number of predictions
length(forest_pred)

forest_cm <- confusionMatrix(
  data = forest_pred, reference = test_data$Species
)

# confusion matrix
forest_cm$table

