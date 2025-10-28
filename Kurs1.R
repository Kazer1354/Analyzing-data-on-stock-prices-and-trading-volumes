


library(tidyverse)
library(readr)

apple_data <- read_csv("Apple Stock Price History.csv")
head(apple_data)

str(apple_data)
summary(apple_data)

apple_data <- apple_data %>%
  mutate(`Change %` = as.numeric(gsub("%", "", `Change %`)),
         Vol. = as.numeric(gsub("M", "", `Vol.`)) * 1e6,
         Date = as.Date(Date, format="%m/%d/%Y"))

colSums(is.na(apple_data))

any(duplicated(apple_data))

cor(scaled_data)

scaled_data <- apple_data %>%
  select(Open, High, Low, Vol., `Change %`) %>%
  scale()

head(scaled_data)

# Гистограмма распределения цены закрытия
ggplot(apple_data, aes(x = Price)) +
  geom_histogram(binwidth = 1, fill = "skyblue", color = "black") +
  labs(title = "Распределение цены закрытия", x = "Цена", y = "Частота")

# Гистограмма распределения объёма торгов
ggplot(apple_data, aes(x = Vol.)) +
  geom_histogram(binwidth = 5000000, fill = "orange", color = "black") +
  labs(title = "Распределение объёма торгов", x = "Объём", y = "Частота")

# Боксплот по цене закрытия
ggplot(apple_data, aes(y = Price)) +
  geom_boxplot(fill = "lightgreen") +
  labs(title = "Боксплот цены закрытия")

# Диаграмма рассеяния: Объём vs Цена
ggplot(apple_data, aes(x = Vol., y = Price)) +
  geom_point(alpha = 0.5, color = "steelblue") +
  geom_smooth(method = "lm", se = FALSE, color = "red") +
  labs(title = "Зависимость цены от объёма торгов", x = "Объём", y = "Цена закрытия")

# Установка пакета
install.packages("corrplot")
library(corrplot)

# Подмножество числовых данных
num_data <- apple_data %>% select(Price, Open, High, Low, Vol., `Change %`)

# Корреляционная матрица (Пирсон)
cor_matrix <- cor(num_data, use = "complete.obs", method = "pearson")

# Визуализация корреляционной матрицы
corrplot(cor_matrix, method = "color", type = "upper", tl.col = "black", addCoef.col = "black")

# Тест Спирмена (пример: Price и Vol)
spearman_test <- cor.test(apple_data$Price, apple_data$Vol., method = "spearman")
print(spearman_test)

install.packages("zoo")

# Линейный график цены по времени
ggplot(apple_data, aes(x = Date, y = Price)) +
  geom_line(color = "blue") +
  labs(title = "Изменение цены закрытия во времени", x = "Дата", y = "Цена")

# Линейный график объёма по времени
ggplot(apple_data, aes(x = Date, y = Vol.)) +
  geom_line(color = "darkorange") +
  labs(title = "Динамика объёма торгов", x = "Дата", y = "Объём")



library(dplyr)
library(ggplot2)
library(zoo)

# Упорядочим данные по дате
apple_data <- apple_data %>%
  arrange(Date) %>%
  mutate(
    # Скользящая средняя за 7 дней
    SMA_Price = zoo::rollmean(Price, 7, fill = NA, align = "right"),
    
    # Отклонение от скользящей средней
    Diff = Price - SMA_Price
  )

# Порог отклонения: два стандартных отклонения
threshold <- sd(apple_data$Diff, na.rm = TRUE) * 2

# Выбросы: если отклонение превышает порог
apple_data <- apple_data %>%
  mutate(Outlier = ifelse(!is.na(Diff) & abs(Diff) > threshold, TRUE, FALSE))

ggplot(apple_data, aes(x = as.Date(Date, format="%m/%d/%Y"))) +
  geom_line(aes(y = Price), color = "gray", alpha = 0.5) +
  geom_line(aes(y = SMA_Price), color = "red", linewidth = 1) +
  geom_point(data = filter(apple_data, Outlier == TRUE),
             aes(y = Price), color = "orange", size = 2) +
  labs(
    title = "Анализ цены и выбросов с помощью скользящей средней",
    x = "Дата",
    y = "Цена"
  )

library(dplyr)
library(zoo)

# Упорядочим данные и вычислим скользящую среднюю и отклонение
apple_data <- apple_data %>%
  arrange(Date) %>%
  mutate(
    SMA_Price = zoo::rollmean(Price, 7, fill = NA, align = "right"),
    Diff = Price - SMA_Price,
    Threshold = sd(Diff, na.rm = TRUE) * 2,
    Outlier = ifelse(!is.na(Diff) & abs(Diff) > Threshold, TRUE, FALSE)
  )

# Удаляем строки с выбросами
apple_data_cleaned <- apple_data %>%
  filter(Outlier == FALSE | is.na(Outlier)) %>%
  select(-Diff, -Threshold, -Outlier)  # Убираем вспомогательные столбцы

# Базовая описательная статистика
summary(apple_data_cleaned[, c("Open", "High", "Low", "Vol.", "Change %")])

# Стандартное отклонение и дисперсия
sapply(apple_data_cleaned[, c("Open", "High", "Low", "Vol.", "Change %")], sd, na.rm = TRUE)
sapply(apple_data_cleaned[, c("Open", "High", "Low", "Vol.", "Change %")], var, na.rm = TRUE)

# Создание группы по уровню объёма
apple_data_cleaned <- apple_data_cleaned %>%
  mutate(Vol_Group = ifelse(Vol. > median(Vol., na.rm = TRUE), "High", "Low"))

# t-тест
t_test_result <- t.test(Price ~ Vol_Group, data = apple_data_cleaned)
print(t_test_result)

apple_data_cleaned <- apple_data_cleaned %>%
  mutate(Weekday = weekdays(as.Date(Date)))

anova_result <- aov(`Change %` ~ Weekday, data = apple_data_cleaned)
summary(anova_result)

# Категория роста/падения
apple_data_cleaned <- apple_data_cleaned %>%
  mutate(Direction = ifelse(`Change %` > 0, "Up", "Down"))

# Разбиваем объём на категории
apple_data_cleaned <- apple_data_cleaned %>%
  mutate(Volume_Level = ifelse(Vol. > median(Vol., na.rm = TRUE), "High", "Low"))

# Таблица сопряжённости
table_test <- table(apple_data_cleaned$Direction, apple_data_cleaned$Volume_Level)

# Chi-squared test
chisq_result <- chisq.test(table_test)
print(chisq_result)

# Линейная регрессия
model <- lm(Price ~ Vol. + `Change %` + Open + High + Low, data = apple_data_cleaned)
summary(model)

# Создаём бинарный таргет: 1 — рост цены, 0 — падение или без изменений
apple_data_cleaned$Target <- ifelse(apple_data_cleaned$`Change %` > 0, 1, 0)

# Проверим наличие новой переменной
table(apple_data_cleaned$Target)

set.seed(123)
# Деление данных
train_index <- sample(seq_len(nrow(apple_data_cleaned)), size = 0.7 * nrow(apple_data_cleaned))
train_data <- apple_data_cleaned[train_index, ]
test_data <- apple_data_cleaned[-train_index, ]

# Обучение модели логистической регрессии
logit_model <- glm(Target ~ Open + High + Low + Vol. + `Change %`, data = train_data, family = binomial)
summary(logit_model)

# Предсказание вероятностей на тестовой выборке
test_data$pred_prob <- predict(logit_model, newdata = test_data, type = "response")

# Классификация по порогу 0.5
test_data$pred_class <- ifelse(test_data$pred_prob > 0.5, 1, 0)

# Матрица ошибок
table(Predicted = test_data$pred_class, Actual = test_data$Target)

  


# Нормализация вручную
normalize <- function(x) {
  return ((x - min(x)) / (max(x) - min(x)))
}

train_data_norm <- train_data
test_data_norm <- test_data

features <- c("Open", "High", "Low", "Vol.", "Change %")

for (f in features) {
  min_val <- min(train_data[[f]], na.rm = TRUE)
  max_val <- max(train_data[[f]], na.rm = TRUE)
  train_data_norm[[f]] <- (train_data[[f]] - min_val) / (max_val - min_val)
  test_data_norm[[f]] <- (test_data[[f]] - min_val) / (max_val - min_val)
}

library(class)

set.seed(123)

# Нормализация (как в пункте 2)

# Подготовка данных
train_X <- train_data_norm[, features]
test_X <- test_data_norm[, features]
train_Y <- train_data$Target
test_Y <- test_data$Target

# Обучение и предсказание KNN (k=5)
k <- 5
knn_pred <- knn(train = train_X, test = test_X, cl = train_Y, k = k)

# Матрица ошибок
confusion_matrix <- table(Predicted = knn_pred, Actual = test_Y)
print(confusion_matrix)

# Точность
accuracy <- sum(diag(confusion_matrix)) / sum(confusion_matrix)
cat("Accuracy:", accuracy, "\n")


install.packages("prophet")
library(factoextra)


# Масштабируем данные для кластеризации
data_for_clustering <- scale(apple_data_cleaned[, c("Open", "High", "Low", "Vol.", "Change %")])

# Определение оптимального числа кластеров
fviz_nbclust(data_for_clustering, kmeans, method = "wss") + 
  ggtitle("Метод локтя для выбора числа кластеров")

# Обучение модели K-means с 3 кластерами
set.seed(123)
kmeans_result <- kmeans(data_for_clustering, centers = 3, nstart = 25)

# Добавление номеров кластеров в данные
apple_data_cleaned$cluster <- as.factor(kmeans_result$cluster)

# Визуализация кластеров с помощью PCA
fviz_cluster(kmeans_result, data = data_for_clustering, ellipse.type = "norm",
             geom = "point", stand = FALSE) +
  ggtitle("Результаты кластеризации методом K-means (k=3)")

dist_matrix <- dist(data_for_clustering, method = "euclidean")
hc <- hclust(dist_matrix, method = "ward.D2")
plot(hc, main = "Дендрограмма иерархической кластеризации", xlab = "", sub = "")
rect.hclust(hc, k = 3, border = "red")
hc_clusters <- cutree(hc, k = 3)
table(hc_clusters)

library(forecast)

# Создание временного ряда (например, цена закрытия)
price_ts <- ts(apple_data_cleaned$Price, frequency = 252)  # 252 торговых дня в году

# Автоматический подбор модели ARIMA
arima_model <- auto.arima(price_ts)
summary(arima_model)

# Прогноз на 30 дней вперёд
forecast_arima <- forecast(arima_model, h = 30)

# Визуализация прогноза
plot(forecast_arima, main = "Прогноз цены с помощью модели ARIMA")

library(prophet)

# Подготовка данных
df_prophet <- apple_data_cleaned[, c("Date", "Price")]
colnames(df_prophet) <- c("ds", "y")

# Обучение модели Prophet
m <- prophet(df_prophet)

# Создание будущих точек для прогноза
future <- make_future_dataframe(m, periods = 30)

# Получение прогноза
forecast <- predict(m, future)

# Визуализация прогноза
plot(m, forecast) + ggtitle("Прогноз временного ряда с помощью Prophet")

