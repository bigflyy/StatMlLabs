# Лабораторная работа №2
# Интервальные оценки параметров нормального распределения

# Задаем параметры нормального распределения: X ~ N[a, sigma]
a_true = 5       # Истинное математическое ожидание (a)
sigma_true = 2   # Истинное СКО (sigma)
alpha = 0.05     # Уровень значимости

# Заданные объемы выборок 
N_values = c(100, 500, 1000) 

# Векторы для сохранения результатов (потребуются для пункта 6)
means = numeric(length(N_values))
ci_known_left = numeric(length(N_values))
ci_known_right = numeric(length(N_values))
ci_unk_left = numeric(length(N_values))
ci_unk_right = numeric(length(N_values))

# Настройка графического окна для отображения 6 графиков (3 строки x 2 столбца)
par(mfrow = c(3, 2))

for (i in 1:length(N_values)) {
  N = N_values[i]
  
  # === ПУНКТ 1. Генерация выборки ===
  # Генерируем случайную выборку из N(a, sigma)
  x = rnorm(N, mean = a_true, sd = sigma_true)
  
  # === ПУНКТ 2. Построение квантильных графиков и гистограмм === 
  # Гистограмма с теоретической кривой плотности
  hist(x, freq = FALSE, col = "lightblue",
       main = paste("Гистограмма N =", N), xlab = "x", ylab = "Плотность")
  # Теоретическая плотность нормального распределения 
  curve(dnorm(x, mean = a_true, sd = sigma_true), add = TRUE, col = "red", lwd = 2)

  # Квантильный график (Q-Q plot) для проверки на нормальность 
  qqnorm(x, main = paste("Q-Q Plot N =", N), col = "blue")
  qqline(x, col = "red", lwd = 2)
  # 100/500/1000 квантилей из выборки И нормального распределения, и проводим через них прямую. точка - теор. и эмпирич.

  
  # === ПУНКТ 3. Оценки числовых характеристик 
  x_mean = mean(x)   # выборочное среднее 
  x_var = var(x)     # выборочная дисперсия 
  x_sd = sd(x)       # выборочное СКО 
  
  cat("\n=== Выборка N =", N, "===\n")
  cat("Выборочное среднее: ", x_mean, "\n")
  cat("Выборочная дисперсия:", x_var, "\n")
  cat("Выборочное СКО:     ", x_sd, "\n")
  
  means[i] = x_mean # Сохраняем среднее для графика из Пункта 6
  
  # === ПУНКТ 4. ДИ при известном значении дисперсии === 
  # Используем квантиль стандартного нормального распределения
  z_quant = qnorm(1 - alpha/2) 
  margin_known = z_quant * (sigma_true / sqrt(N))
  
  ci_known_left[i] = x_mean - margin_known
  ci_known_right[i] = x_mean + margin_known
  
  cat("ДИ (известная дисп.): [", ci_known_left[i], ";", ci_known_right[i], "]\n")
  
  # Получаем из того что выборочное среднее распределено согласно нормальному распределению, мы его стандартизируем (минус мат ожидание, делить на ско, распределено согласно стандартному нормальному распределеню, табличное значение, переносим все, получаем из таблицы )
  
  # === ПУНКТ 5. ДИ при неизвестном значении дисперсии ===
  # Используем квантиль распределения Стьюдента с df = N - 1
  t_quant = qt(1 - alpha/2, df = N - 1)
  margin_unk = t_quant * (x_sd / sqrt(N))
  
  ci_unk_left[i] = x_mean - margin_unk
  ci_unk_right[i] = x_mean + margin_unk
  
  cat("ДИ (неизв. дисп.):    [", ci_unk_left[i], ";", ci_unk_right[i], "]\n")
}

# === ПУНКТ 6. График зависимости оценок и ДИ от объема выборки === 
# Возвращаем графическое окно к 1 графику
par(mfrow = c(1, 1))

# Вычисляем лимиты по оси Y, чтобы поместились все точки 
y_min = min(ci_unk_left, ci_known_left)
y_max = max(ci_unk_right, ci_known_right)

# График зависимости точечных оценок (среднего) от N
plot(N_values, means, type = "b", pch = 19, col = "black", 
     ylim = c(y_min, y_max), xlab = "Объем выборки (N)", ylab = "Оценка мат. ожидания",
     main = "Зависимость оценок и ДИ от объема выборки")

# Нанесение левых и правых границ ДИ (неизвестная дисперсия) 
lines(N_values, ci_unk_left, type = "b", pch = 4, col = "blue", lty = 2)
lines(N_values, ci_unk_right, type = "b", pch = 4, col = "blue", lty = 2)

# Нанесение левых и правых границ ДИ (известная дисперсия) 
lines(N_values, ci_known_left, type = "b", pch = 3, col = "red", lty = 3)
lines(N_values, ci_known_right, type = "b", pch = 3, col = "red", lty = 3)

# Линия истинного математического ожидания для наглядности 
abline(h = a_true, col = "darkgreen", lwd = 2)

# Легенда
legend("topright", 
       legend = c("Точечная оценка (среднее)", 
                  "Истинное мат. ожидание",
                  "Границы ДИ (неизв. дисперсия)", 
                  "Границы ДИ (известн. дисперсия)"),
       col = c("black", "darkgreen", "blue", "red"),
       pch = c(19, NA, 4, 3), 
       lty = c(1, 1, 2, 3),
       lwd = c(1, 2, 1, 1))

