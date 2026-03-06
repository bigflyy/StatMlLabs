# Лабораторная работа №1
# Генерация и анализ выборок из непрерывных и дискретных распределений

N = 150  # объём выборки (от 100 до 200 по заданию)

# ==============================
# ЗАДАНИЕ 1: ДИСКРЕТНЫЕ РАСПРЕДЕЛЕНИЯ
# ==============================

# ---------- 1.1 Биномиальное Bin(n=20, p=0.3) ----------
n = 20; p = 0.3; q = 1 - p

# Пункт 1: генерация выборки
x = rbinom(N, n, p)

# Пункт 2: полигон частот и эмпирическая ФР
par(mfrow = c(1, 2))
# table(x) строит таблицу частот: считает количество вхождений каждого уникального vals
# полигон частот: выборочные counts (синий) и теоретические вероятности (красный)
plot(table(x) / N, type = "b", col = "blue", pch = 19, xlim = c(0, n),
     xlab = "x", ylab = "Частота", main = "Полигон частот Bin(20,0.3)")
points(0:n, dbinom(0:n, n, p), type = "b", col = "red", pch = 4)
legend("topright", c("Выборка", "Теория"), col = c("blue","red"), pch = c(19,4))

# эмпирическая ФР (синий) и теоретическая ФР (красный)
plot(ecdf(x), main = "Эмпирическая ФР Bin(20,0.3)", col = "blue")
# c(-1, 0:n) добавляет точку до начала, чтобы теоретическая ФР начиналась с 0
lines(c(-1, 0:n), pbinom(c(-1, 0:n), n, p), type = "s", col = "red")
legend("bottomright", c("Эмпирическая","Теоретическая"), col = c("blue","red"), lwd = 1)

# Пункт 3: выборочные характеристики
cat("=== Биномиальное Bin(20, 0.3) ===\n")
cat("Среднее:   ", mean(x), "\n")
cat("Дисперсия: ", var(x), "\n")
cat("СКО:       ", sd(x), "\n")
cat("Мода:      ", sort(unique(x))[which.max(table(x))], "\n")
cat("Медиана:   ", median(x), "\n")
# отрицательные vals => вправо "скошено"
cat("Асимметрия:", mean((x - mean(x))^3) / sd(x)^3, "\n")
# отрицательные vals => более плоский график
cat("Эксцесс:   ", mean((x - mean(x))^4) / sd(x)^4 - 3, "\n")

# Пункт 4: теоретические MX=np, DX=npq — сравнение
cat("Теор. MX =", n*p, ", DX =", n*p*q, "\n")
cat("|Среднее - MX| =", abs(mean(x) - n*p), "\n")
cat("|Дисперсия - DX| =", abs(var(x) - n*p*q), "\n")

# Пункт 5: оценки параметров
# mean(x) = n*p, var(x) = n*p*q => p_hat = 1 - var/mean, n_hat = mean/p_hat
# Метод моментов - приравнивание теоретических моментов (2ой центральный - дисперсия, и 1ый начальный момент - матожидаение) выборочным моментам
p_hat = 1 - var(x) / mean(x)
n_hat = mean(x) / p_hat
cat("Оценки: n_hat =", round(n_hat,2), "(истинное", n, "),",
    "p_hat =", round(p_hat,4), "(истинное", p, ")\n")

# Пункт 6: критерий хи-квадрат
# Берём наблюдённые counts и теоретические вероятности для каждого vals
counts = as.numeric(table(x))                    # наблюдённые counts
vals = as.numeric(names(table(x)))            # какие vals встретились
th_prob = dbinom(vals, round(n_hat), p_hat)  # теоретические вероятности
th_prob = th_prob / sum(th_prob)               # нормируем чтобы сумма = 1
test = chisq.test(counts, p = th_prob)
test$p.value
# Сравниваем статистику с критическим значением хи-квадрат при alpha=0.05
alpha = 0.05
chi_crit = qchisq(1 - alpha, test$parameter)  # критическое значение
cat("Хи-квадрат =", round(test$statistic, 4), ", df =", test$parameter,
    ", крит. значение =", round(chi_crit, 4), "\n")
# H_0: различий между выборочным и теоретическим распределениями нет
cat(if (test$statistic < chi_crit) "Статистика < крит. значение => H_0 НЕ отвергается\n"
    else "Статистика >= крит. значение => H_0 ОТВЕРГАЕТСЯ\n")

# ---------- 1.2 Геометрическое Geom(p=0.3) ----------
# X = число неудач до первого успеха, P(X=k) = q^k * p, k=0,1,2,...
p = 0.3; q = 1 - p

# Пункт 1
x = rgeom(N, p)

# Пункт 2
par(mfrow = c(1, 2))
k = 0:max(x)
plot(table(x) / N, type = "b", col = "blue", pch = 19,
     xlab = "x", ylab = "Частота", main = "Полигон частот Geom(0.3)")
points(k, dgeom(k, p), type = "b", col = "red", pch = 4)
legend("topright", c("Выборка","Теория"), col = c("blue","red"), pch = c(19,4))

plot(ecdf(x), main = "Эмпирическая ФР Geom(0.3)", col = "blue")
lines(c(-1, k), pgeom(c(-1, k), p), type = "s", col = "red")
legend("bottomright", c("Эмпирическая","Теоретическая"), col = c("blue","red"), lwd = 1)

# Пункт 3
cat("\n=== Геометрическое Geom(0.3) ===\n")
cat("Среднее:   ", mean(x), "\n")
cat("Дисперсия: ", var(x), "\n")
cat("СКО:       ", sd(x), "\n")
cat("Мода:      ", sort(unique(x))[which.max(table(x))], "\n")
cat("Медиана:   ", median(x), "\n")
cat("Асимметрия:", mean((x - mean(x))^3) / sd(x)^3, "\n")
cat("Эксцесс:   ", mean((x - mean(x))^4) / sd(x)^4 - 3, "\n")

# Пункт 4: теоретические MX=q/p, DX=q/p^2
cat("Теор. MX =", q/p, ", DX =", q/p^2, "\n")
cat("|Среднее - MX| =", abs(mean(x) - q/p), "\n")
cat("|Дисперсия - DX| =", abs(var(x) - q/p^2), "\n")

# Пункт 5: оценка параметра
# MX = (1-p)/p => p_hat = 1 / (1 + mean(x))
p_hat = 1 / (1 + mean(x))
cat("Оценка: p_hat =", round(p_hat,4), "(истинное", p, ")\n")

# Пункт 6: критерий хи-квадрат
counts = as.numeric(table(x))
vals = as.numeric(names(table(x)))
th_prob = dgeom(vals, p_hat)
th_prob = th_prob / sum(th_prob)
# Вычисляем значение статистики хи квадрат
test = chisq.test(counts, p = th_prob)
alpha = 0.05
# Получаем критическое значение - квантиль 0.95 (справа от него 5% площади хи квадрат)
# test$parameter - степени свободы
chi_crit = qchisq(1 - alpha, test$parameter)
cat("Хи-квадрат =", round(test$statistic, 4), ", df =", test$parameter,
    ", крит. значение =", round(chi_crit, 4), "\n")
cat(if (test$statistic < chi_crit) "Статистика < крит. значение => H_0 НЕ отвергается\n"
    else "Статистика >= крит. значение => H_0 ОТВЕРГАЕТСЯ\n")


# ==============================
# ЗАДАНИЕ 2: НЕПРЕРЫВНЫЕ РАСПРЕДЕЛЕНИЯ
# ==============================

# ---------- 2.1 Экспоненциальное Exp(lambda=2) ----------
# f(x) = lambda * exp(-lambda*x), MX = 1/lambda, DX = 1/lambda^2
lam = 2

# Пункт 1
x = rexp(N, rate = lam)
# Пункт 2: гистограмма + теоретическая плотность + оценка плотности
hist(x, freq = FALSE, col = "lightblue", main = "Гистограмма Exp(2)",
     xlab = "x", ylab = "Плотность")
curve(dexp(x, rate = lam), add = TRUE, col = "red", lwd = 2)
# density "Ядерная оценка плотности - рисуем гауссиану в каждой точке
# и складываем потом все гауссианы в каждой точке чтобы получить график.
# слева меньше, потому что там мы теряем половину плотности она уходит < 0 
lines(density(x), col = "green3", lwd = 2, lty = 2)
legend("topright", c("Теоретическая","Ядерная оценка"),
       col = c("red","green3"), lwd = 2, lty = c(1,2))

  # Пункт 3
cat("\n=== Экспоненциальное Exp(2) ===\n")
cat("Среднее:   ", mean(x), "\n")
cat("Дисперсия: ", var(x), "\n")
cat("СКО:       ", sd(x), "\n")
d = density(x); cat("Мода:      ", d$x[which.max(d$y)], "\n")
cat("Медиана:   ", median(x), "\n")
cat("Асимметрия:", mean((x - mean(x))^3) / sd(x)^3, "\n")
cat("Эксцесс:   ", mean((x - mean(x))^4) / sd(x)^4 - 3, "\n")

# Пункт 4: теоретические MX=1/lambda, DX=1/lambda^2
cat("Теор. MX =", 1/lam, ", DX =", 1/lam^2, "\n")
cat("|Среднее - MX| =", abs(mean(x) - 1/lam), "\n")
cat("|Дисперсия - DX| =", abs(var(x) - 1/lam^2), "\n")

# Пункт 5: оценка параметра
# MX = 1/lambda => lambda_hat = 1/mean(x)
lam_hat = 1 / mean(x)
cat("Оценка: lambda_hat =", round(lam_hat,4), "(истинное", lam, ")\n")

# Пункт 6: критерий хи-квадрат
# Берём интервалы из гистограммы, раздвигаем крайние breaks
counts = hist(x, plot = FALSE)$counts    # абсолютные counts
breaks = hist(x, plot = FALSE)$breaks    # breaks интервалов
num_bins = length(counts)                 # число интервалов
breaks[1] = -Inf; breaks[num_bins+1] = Inf  # раздвигаем до бесконечности
cdf_vals = pexp(breaks, rate = lam_hat)   # vals ФР на границах
th_prob = cdf_vals[2:(num_bins+1)] - cdf_vals[1:num_bins]  # теор. вероятности по интервалам
test = chisq.test(counts, p = th_prob)
alpha = 0.05
chi_crit = qchisq(1 - alpha, test$parameter)
cat("Хи-квадрат =", round(test$statistic, 4), ", df =", test$parameter,
    ", крит. значение =", round(chi_crit, 4), "\n")
cat(if (test$statistic < chi_crit) "Статистика < крит. значение => H_0 НЕ отвергается\n"
    else "Статистика >= крит. значение => H_0 ОТВЕРГАЕТСЯ\n")


# ---------- 2.2 Гамма Gamma(alpha=3, beta=2) ----------
# f(x) = x^(a-1)*exp(-b*x)*b^a/Gamma(a), MX=a/b, DX=a/b^2
# В R: shape=alpha, rate=beta
a = 3; b = 2

# Пункт 1
x = rgamma(N, shape = a, rate = b)

# Пункт 2
hist(x, freq = FALSE, col = "lightyellow", main = "Гистограмма Gamma(3,2)",
     xlab = "x", ylab = "Плотность", ylim=c(0,0.6))
curve(dgamma(x, shape = a, rate = b), add = TRUE, col = "red", lwd = 2)
lines(density(x), col = "green3", lwd = 2, lty = 2)
legend("topright", c("Теоретическая","Ядерная оценка"),
       col = c("red","green3"), lwd = 2, lty = c(1,2))

# Пункт 3
cat("\n=== Гамма Gamma(3, 2) ===\n")
cat("Среднее:   ", mean(x), "\n")
cat("Дисперсия: ", var(x), "\n")
cat("СКО:       ", sd(x), "\n")
d = density(x); cat("Мода:      ", d$x[which.max(d$y)], "\n")
cat("Медиана:   ", median(x), "\n")
cat("Асимметрия:", mean((x - mean(x))^3) / sd(x)^3, "\n")
cat("Эксцесс:   ", mean((x - mean(x))^4) / sd(x)^4 - 3, "\n")

# Пункт 4: теоретические MX=alpha/beta, DX=alpha/beta^2
cat("Теор. MX =", a/b, ", DX =", a/b^2, "\n")
cat("|Среднее - MX| =", abs(mean(x) - a/b), "\n")
cat("|Дисперсия - DX| =", abs(var(x) - a/b^2), "\n")

# Пункт 5: оценки параметров
# MX = a/b, DX = a/b^2 => b_hat = mean/var, a_hat = mean*b_hat
b_hat = mean(x) / var(x)
a_hat = mean(x) * b_hat
cat("Оценки: alpha_hat =", round(a_hat,4), "(истинное", a, "),",
    "beta_hat =", round(b_hat,4), "(истинное", b, ")\n")

# Пункт 6: критерий хи-квадрат
counts = hist(x, plot = FALSE)$counts
breaks = hist(x, plot = FALSE)$breaks
num_bins = length(counts)
breaks[1] = -Inf; breaks[num_bins+1] = Inf
cdf_vals = pgamma(breaks, shape = a_hat, rate = b_hat)
th_prob = cdf_vals[2:(num_bins+1)] - cdf_vals[1:num_bins]
test = chisq.test(counts, p = th_prob)
alpha = 0.05
chi_crit = qchisq(1 - alpha, test$parameter)
cat("Хи-квадрат =", round(test$statistic, 4), ", df =", test$parameter,
    ", крит. значение =", round(chi_crit, 4), "\n")
cat(if (test$statistic < chi_crit) "Статистика < крит. значение => H_0 НЕ отвергается\n"
    else "Статистика >= крит. значение => H_0 ОТВЕРГАЕТСЯ\n")

