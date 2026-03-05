# Считываем данные (в файле столбцы SickBeforeTreatment, HealthyBeforeTreatment, SickAfterTreatment, HealthyAfterTreatment)
# СВ - больные до лекарства
# EB - здоровые до лекарства
# CA - больные после лекарства
# ЕА - здоровые после лекарства 
# 30 пациентов
# 50 здоровых 

pulse <- read.table("pulse.txt", header = TRUE, fill=TRUE)

# 1. Проверка на нормальность
# Графически (QQ-plot)
par(mfrow=c(2,2)) # Сетка 2x2 для графиков
qqnorm(pulse$SickBeforeTreatment, main="Нормальность SickBeforeTreatment"); qqline(pulse$SickBeforeTreatment)
qqnorm(pulse$HealthyBeforeTreatment, main="Нормальность HealthyBeforeTreatment"); qqline(pulse$HealthyBeforeTreatment)
qqnorm(pulse$SickAfterTreatment, main="Нормальность SickAfterTreatment"); qqline(pulse$SickAfterTreatment)
qqnorm(pulse$HealthyAfterTreatment, main="Нормальность HealthyAfterTreatment"); qqline(pulse$HealthyAfterTreatment)

# Тест Шапиро-Уилка (p > 0.05 означает нормальность)
# Выборки до лечения - принимаем H0, нормально распределены
shapiro.test(pulse$SickBeforeTreatment)
shapiro.test(pulse$HealthyBeforeTreatment)
# После лечения - H1, не нормально
shapiro.test(pulse$SickAfterTreatment)
shapiro.test(pulse$HealthyAfterTreatment)

# 2. Сравнение "До" и "После" (зависимые выборки)
# парный t-test: для сравнения двух зависимых (парных) выборок
# вычисляем статистику: среднее арифмитическое разностей (d^) делим на корень из средней дисперсии (среднее СКО?)

# Для пациентов (SickBeforeTreatment vs SickAfterTreatment)
t.test(pulse$SickBeforeTreatment, pulse$SickAfterTreatment, paired = TRUE)

# После и до лечения одинаковые распределения => не сработало (H0)

# Для здоровых (HealthyBeforeTreatment vs HealthyAfterTreatment)
t.test(pulse$HealthyBeforeTreatment, pulse$HealthyAfterTreatment, paired = TRUE)

# p_value < 0.05, принимаем H1, распределения измнились, снижает пульс у здоровых людей)

# Графики
boxplot(pulse$SickBeforeTreatment, pulse$SickAfterTreatment, names=c("Больные До", "Больные После"), col=c("red", "green"), ylim=c(50,105))
boxplot(pulse$HealthyBeforeTreatment, pulse$HealthyAfterTreatment, names=c("Здоровые До", "Здоровые После"), col=c("blue", "lightblue"), ylim=c(50,105))

# 3. Сравнение "Здоровые" и "Больные" (независимые выборки)
# тест Уэлча, независимые выборки, разный размер групп, не предполагает что дисперсии равны 
# (x1^ - x2^) / ( (s1^2 / n1) + (s2^2/ n2) ) 

# До лечения (SickBeforeTreatment vs HealthyBeforeTreatment)
t.test(pulse$SickBeforeTreatment, pulse$HealthyBeforeTreatment)

# Неоднородны; p_value < 0.05 => H1

# После лечения (SickAfterTreatment vs HealthyAfterTreatment)
t.test(pulse$SickAfterTreatment, pulse$HealthyAfterTreatment)

# Все ещё p_value < 0.05 => H1 (Ещё более неоднородны)

# Графики
boxplot(pulse$SickBeforeTreatment, pulse$HealthyBeforeTreatment, names=c("Больные", "Здоровые"), main="До лечения", ylim=c(50,105))
boxplot(pulse$SickAfterTreatment, pulse$HealthyAfterTreatment, names=c("Больные", "Здоровые"), main="После лечения", ylim=c(50,105))





# Считываем данные оценок
grades_data <- read.delim("grades.txt", header = TRUE, fileEncoding = "UTF-16LE")

# Проверка: посмотреть, как прочитались данные
tbl <- table(
  Group = rep(c("Group.1", "Group.2", "Group.3", "Group.4"), each = 30),
  Grade = c(grades_data$Group.1, grades_data$Group.2, 
            grades_data$Group.3, grades_data$Group.4)
)
tbl

nrow(grades_data)
# 30 людей, выборка малая, значения меньше 5 => Фишер

# 2. Критерий Хи-квадрат
# Проверяем гипотезу о независимости
chisq_result <- chisq.test(tbl)
print(chisq_result)

# связь между группой и оценкой есть


