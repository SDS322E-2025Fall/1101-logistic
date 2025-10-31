library(tidyverse)
library(patchwork)
library(plotROC)
library(caret)

penguins_clean <- as_tibble(penguins) |> na.omit() |>
  mutate(sex = ...)
penguins_clean


# fit a logistic model
mod1 <- ...(sex ~ body_mass + flipper_len, family = ..., data = penguins_clean)
summary(mod1)

# obtain the coefficients


# predict the linear predictors
predict(mod1, ...)

# predict the probabilities
predict(mod1, ...)


# predict the sex
penguins_pred <- penguins_clean |>
  select(species, bill_len:sex) |>
  mutate(pred = predict(mod1, type = "..."),
         class = ...)
head(penguins_pred, 5)

# create a confusion matrix
res <- confusionMatrix(
  reference = as.factor(penguins_pred$sex),
  data = as.factor(penguins_pred$class))
res$table


# plot the ROC curve to find the best
penguins_clean |>
  mutate(pred = ...) |>
  ggplot() +
  geom_xxx(aes(...))

# build different models and compare
mod2 <- glm(sex ~ body_mass + flipper_len + species,  family = binomial,
            data = penguins_clean)
mod3 <- glm(sex ~ body_mass + flipper_len + bill_len + bill_dep + species,
            family = binomial, data = penguins_clean)


tibble(
  mod1 = mod1 |> predict(type = "response"),
  mod2 = mod2 |> predict(type = "response"),
  mod3 = mod3 |> predict(type = "response"),
  sex = penguins_clean$sex
) |>
  mutate(id = row_number()) |>
  pivot_longer(-c(id, sex), names_to = "model",
               values_to = "prediction") |>
  ggplot(aes(d = sex,
             m = prediction,
             color = model)) +
  geom_roc()
