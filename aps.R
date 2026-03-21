library(tidyverse)
library(dplyr)
library(MASS)

aps_failure_raw <- read.csv("C:/Users/v.slaboshpytskyi_tip/Desktop/R/archive/aps_failure_training_set.csv")
names(aps_failure_raw)

aps_failure_processed <- aps_failure_raw |> 
  mutate(across(-class, as.numeric)) |>
  filter(if_all(everything(), ~ !is.numeric(.) | (!is.na(.) & !is.infinite(.))))

gsimple(
  aps_failure_processed |>
    filter(class == "pos")
)

View(aps_failure_processed)

cor(aps_failure_processed |> select(-start))

pairs(
  aps_failure_processed |>
    select(-class) |>
    select(1:15)
)

# ag_001 ~ ag_002
# ae_000 ~ af_000
# ag_003 ~ ag_004

#lm.fit <- lm(formula = aa_000 ~ ab_000, data = aps_failure_raw)

aps_proc.fit <- lm(formula = aa_000 ~ ., data = aps_failure_processed)

summary(aps_proc.fit)

#summary(lm.fit)


ggplot(
  data = aps_failure_processed,
  mapping = aes(x = ae_000, y = af_000, color = class)
) + geom_point() +
  geom_smooth(method = "lm")
