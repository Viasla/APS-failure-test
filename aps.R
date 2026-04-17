install.packages("tidyverse", dependencies = TRUE)
install.packages("stringi")
library(glm2)
library(pROC)
library(tidyverse)


# Reading aps failure data file

aps_failure_raw <- read_csv(
  file = "archive/aps_failure_test_set.csv",
  col_types = cols(class = col_character(), .default = col_number()),
  na = c("na")
) |> rename_with(~ gsub("_", "", .x))

# aps_failure_raw %>%
#  group_by(class, aa000) %>%
#  summarize(
#    everage_value = mean(ab000, na.rm = TRUE)
#  )

# Mutating aps_failure_raw for different purposes

# replacing one column with two: is na was present and values without na's
aps_failure_proc <- aps_failure_raw |>
  mutate(
    across(
      where(is.numeric),
      list(
        na = ~ is.na(.x),
        fill = ~ {
          # l <- quantile(.x, probs = 0.5, na.rm = TRUE)
          m <- median(.x, na.rm = TRUE)
          # m <- mean(.x[.x < l], na.rm = TRUE)
          if_else(is.na(.x), m, .x)
        }
      ),
      .names = "{.col}{.fn}"
    )
  ) |>
  select(
    -any_of(names(aps_failure_raw |> select(-class))), -cd000fill
  )

names(aps_failure_proc)

# Changing order of columns in aps_failure_proc
aps_failure_proc.ordered <- aps_failure_proc |>
  select(
    order(
      if_else(grepl("fill$", names(aps_failure_proc)), 1L, 2L),
      seq_along(names(aps_failure_proc))
    )
  )

aps_failure_proc.fill <- aps_failure_proc |>
  select(matches("fill$"))

aps_failure_proc.na <- aps_failure_proc |>
  select(matches("na$"))

# use boxplot to detect outliers
# boxplot(aps_failure_proc$aa000Lfilled)
# b <- boxplot(aps_failure_raw$aa000)
# ?boxplot
# b


# visualizing missing data

aps_failure_raw.na.mat <- is.na(aps_failure_raw |> select(-class))

df_long <- as.data.frame(aps_failure_raw.na.mat) |>
  # mutate(row = row_number()) |>
  tibble::rowid_to_column(var = "row") |>
  pivot_longer(-row, names_to = "col", values_to = "value")

df_long %>%
  count(col, value) %>%
  pivot_wider(names_from = value, values_from = n, values_fill = 0) %>%
  View()

show_boxplots_for_col_family <- function(col_prefix = "ag") {
  aps_failure_raw %>%
    select(class, starts_with(col_prefix)) %>%
    mutate(across(-class, log1p)) %>%
    pivot_longer(cols = -class) %>%
    ggplot(
      aes(x = class, y = value, fill = class)
    ) +
    geom_boxplot() +
    facet_wrap(facets = vars(name), scales = "free_y")
}
show_boxplots_for_col_family("ag")
show_boxplots_for_col_family("ay")
show_boxplots_for_col_family("az")

mod_data <- aps_failure_raw %>%
  select(class, starts_with("az")) %>%
  na.omit() %>%
  mutate(across(-class, log1p),
    class = factor(class)
  )
summary(mod_data)
mod_data_neg <- mod_data %>%
  filter(class == "neg") %>%
  sample_n(size = 500)
mod_data_balanced <- bind_rows(
  mod_data_neg,
  mod_data %>% filter(class == "pos")
)
mod <- glm2(class ~ ., data = mod_data_balanced, family = "binomial")
summary(mod)
predicted_probs <- predict(
  mod,
  newdata = mod_data_balanced,
  type = "response"
)

predicted_probs <- predict(
  mod,
  newdata = mod_data,
  type = "response"
)

predicted_probs %>% hist()
predicted_class <- ifelse(
  predicted_probs > 0.5,
  "pos",
  "neg"
) |> as.factor()
library(caret)
confusionMatrix(
  predicted_class,
  mod_data$class,
  mode = "everything",
  positive = "pos"
)

# table(predicted_class, mod_data_balanced$class)
# table(predicted_class, mod_data$class)
roc(
  factor(mod_data$class, ordered = TRUE),
  factor(predicted_class, ordered = TRUE)
) |> plot(print.auc = TRUE)

ggplot(df_long, aes(x = col, y = row, fill = value)) +
  geom_raster() +
  scale_fill_manual(values = c("FALSE" = "#e0e0e0", "TRUE" = "black")) +
  scale_y_reverse() +
  theme_void() +
  labs(fill = "is NA", title = "Visualizatoin of missing data aps_failure_raw")

rm(aps_failure_raw.na.mat)
rm(df_long)


# class ~ with high amount missing values ?


# Heatmap

?heatmap

aps_failure_proc.mat <- as.matrix(aps_failure_proc |> select(-class))
# Is not really clear
heatmap(aps_failure_proc.mat)


# dif. version, only filled values

aps_failure_proc.fill.mat <- cor(aps_failure_proc.fill)
# Warning:
# In cor(aps_failure_proc.fill) : the standard deviation is zero
# is it bad?

temp <- sapply(aps_failure_raw, function(x) length(unique(x)))

temp <- sapply(aps_failure_proc.fill, function(x) length(unique(x)) == 1)
names(temp[temp == TRUE])
rm(temp)

# cd000fill is without variation
# cd000 ~ class ?

table(aps_failure_raw$cd000, aps_failure_raw$class, useNA = "ifany") |>
  prop.table()


aps_failure_proc.fill.mat <- cor(aps_failure_proc.fill |> select(-cd000fill))

df_long <- as.data.frame(aps_failure_proc.fill.mat) |>
  mutate(row = row_number()) |>
  pivot_longer(-row, names_to = "col", values_to = "value")

ggplot(df_long, aes(x = col, y = row, fill = value)) +
  geom_raster() +
  scale_fill_gradient2(low = "blue", high = "red", mid = "white", midpoint = 0) +
  theme_minimal() +
  labs(fill = "Heat corelation", title = "Heat map of aps_failure_proc.fill")

rm(aps_failure_proc.fill.mat)
rm(df_long)


# Heatmap with aps_failure_proc.ordered

aps_failure_proc.friendly <- aps_failure_proc.ordered |>
  mutate(class = class == "pos")

aps_failure_proc.ordered.mat <- cor(aps_failure_proc.friendly)

df_long <- as.data.frame(aps_failure_proc.ordered.mat) |>
  mutate(row = row_number()) |>
  pivot_longer(-row, names_to = "col", values_to = "value")

ggplot(df_long, aes(x = col, y = row, fill = value)) +
  geom_raster() +
  scale_fill_gradient2(low = "blue", high = "red", mid = "white", midpoint = 0) +
  theme_minimal() +
  labs(fill = "Heat corelation", title = "Heat map of aps_failure_proc.fill")

rm(aps_failure_proc.fill.mat)
rm(df_long)

# alternatywy?


# grupowanie?

what <- aps_failure_raw |>
  summarize(
    across(
      -class,
      list(
        mean = ~ mean(.x, na.rm = TRUE),
        min = ~ min(.x, na.rm = TRUE),
        max = ~ max(.x, na.rm = TRUE),
        na = ~ sum(is.na(.x)),
        naproc = ~ sum(is.na(.x)) / length(.x)
      )
    )
  ) |>
  pivot_longer(
    everything(),
    names_to = c("column", "stat"),
    names_sep = "_"
  ) |>
  pivot_wider(
    names_from = stat,
    values_from = value
  )

ggplot(
  data = what,
  mapping = aes(x = column, y = naproc)
) +
  geom_bar(stat = "identity")

print(what, n = 9999)

# quantile


h <- hist(aps_failure_raw$aa_000)

print(h$counts)

# histogram values: ag, ay, az, ba, cn, cs, ee

# Nie wyrzucać NA, zbadać
aps_failure_processed <- aps_failure_raw |>
  select(!matches("ag|ay|az|ba|cn|cs|ee")) |>
  filter(if_all(everything(), ~ !is.numeric(.) | (!is.na(.) & !is.infinite(.))))


names(aps_failure_processed)


View(aps_failure_processed)

# metoda dla wizualizacji dużej ilości zmienych
# graficzna wizualicja, heat map
# jak wizualizować braki danych

cor(aps_failure_raw |> select(2:171))


pairs(
  aps_failure_raw |>
    select(2:10),
  na.action = na.omit
)

pairs(
  aps_failure_processed |>
    select(-class)
)


# lm.fit <- lm(formula = aa_000 ~ ab_000, data = aps_failure_raw)

aps_proc.fit <- lm(formula = aa_000 ~ ., data = aps_failure_processed)

summary(aps_proc.fit)

# summary(lm.fit)

options(scipen = 9999)

summary(aps_failure_raw$ac_000)

factor(aps_failure_raw$class)

print(as.data.frame(aps_failure_raw))

# ag_001 ~ ag_002
# ae_000 ~ af_000
# ag_003 ~ ag_004

ggplot(
  data = aps_failure_raw,
  mapping = aes(x = log(ad_000), y = log(ae_000), color = class, shape = class)
) +
  geom_point()
