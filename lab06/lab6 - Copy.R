# Лабораторная работа №6: Регрессионный анализ
# Установка необходимых библиотек (раскомментируйте, если не установлены)
# install.packages("lmtest") 
# install.packages("ggplot2")

library(lmtest) # Для теста Бройша-Пагана
library(ggplot2)

# 1. Импорт данных [cite: 3]
# Используем read.csv2, так как в данных разделитель ';' и запятая как десятичный знак
data <- read.csv2("flatsR.csv", fileEncoding = "UTF-8", stringsAsFactors = TRUE)

# 2. Переименование столбцов (латиницей) [cite: 4]
colnames(data) <- c("type", "price", "floor", "max_floor", "area", "furniture")

# 3. Визуализация данных [cite: 5, 6]
# Гистограмма цены
hist(data$price, main="Гистограмма цены", xlab="Цена", col="skyblue")
# Диаграмма рассеяния (Цена vs Площадь)
plot(data$area, data$price, main="Цена vs Площадь", xlab="Площадь", ylab="Цена")
# Диаграмма размаха по наличию мебели
boxplot(price ~ furniture, data=data, main="Цена в зависимости от мебели")

# 4. Проверка взаимосвязей [cite: 7]
# Матрица корреляций (только для числовых данных)
cor(data[, c("price", "floor", "max_floor", "area")])

# 5. Парная модель регрессии: Цена от Метража [cite: 8]
# Формула: Y = ??0 + ??1*X + ??
# где Y - цена, X - площадь, ??0 - интерцепт, ??1 - коэффициент наклона
model_simple <- lm(price ~ area, data = data)
summary(model_simple)

# 6. Проверка остатков на нормальность [cite: 9]
# Тест Шапиро-Уилка. H0: остатки распределены нормально.
# Формула W = (??? ai*x(i))^2 / ???(xi - x_mean)^2
shapiro.test(residuals(model_simple))

# 7. Проверка на гетероскедастичность [cite: 10]
# Тест Бройша-Пагана. H0: дисперсия остатков постоянна (гомоскедастичность)
bptest(model_simple)

# 8. Устранение гетероскедастичности [cite: 11, 12]
# Способ А: Деление на фактор (взвешенный МНК)
model_weighted <- lm(price ~ area, data = data, weights = 1/area)

# Способ Б: Логарифмирование зависимой переменной
# Формула: ln(Y) = ??0 + ??1*X + ??
data$log_price <- log(data$price)
model_log <- lm(log_price ~ area, data = data)

# 9-11. Новая модель и её проверки [cite: 13, 14, 15]
summary(model_log)
shapiro.test(residuals(model_log))
bptest(model_log)

# 12. Диаграмма рассеяния с линией регрессии и интервалами [cite: 16, 17]
# Доверительный интервал (для среднего) и интервал прогноза (для значения)
new_data <- data.frame(area = seq(min(data$area), max(data$area), length.out = 100))
conf_int <- predict(model_simple, new_data, interval = "confidence")
pred_int <- predict(model_simple, new_data, interval = "prediction")

plot(data$area, data$price, main="Регрессия и интервалы")
abline(model_simple, col="red") # Линия регрессии
lines(new_data$area, conf_int[,2], col="blue", lty=2) # Нижняя граница дов. инт.
lines(new_data$area, conf_int[,3], col="blue", lty=2) # Верхняя граница дов. инт.

# 13. Множественная регрессия [cite: 18]
# Формула: Y = ??0 + ??1*X1 + ??2*X2 + ... + ??k*Xk + ??
model_multi <- lm(price ~ area + floor + max_floor + furniture + type, data = data)
summary(model_multi)

# 14. Удаление незначимых факторов [cite: 19, 20]
# Смотрим на p-value (Pr(>|t|)). Если p > 0.05, фактор незначим.
# Допустим, floor и max_floor оказались незначимы:
model_multi_final <- lm(price ~ area + furniture, data = data)
summary(model_multi_final)

# 15. Прогноз для «своей квартиры» [cite: 21]
# Пример: площадь 40, мебель "есть"
my_flat <- data.frame(area = 40, furniture = "есть")
predict(model_multi_final, my_flat)

# 16-17. Анализ остатков и логарифмирование [cite: 22, 23]
plot(model_multi_final) # Графический анализ
model_multi_log <- lm(log(price) ~ area + furniture, data = data)
summary(model_multi_log)

