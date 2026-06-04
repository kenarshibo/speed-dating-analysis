library("lmtest")
library("dplyr")
library("car")
library("sandwich")
data = read.csv("r19i_os26c.csv")

data2 = select(data, oj13.2, o_age, oh5, o_educ, status, oj6.2, o_marst)

# oj13.2 - зарплата
# 0h5 - пол 
# o_marst - семейное положение
# status - тип населенного пункта
# o_educ - образование
# oj6.2 - рабочая неделя
# o_age - возраст

#исключаем строки без значений
data2 = na.omit(data2)

# нормализация данных о заработной плате
sal1 = as.character(data2$oj13.2)  # переводим колонку с зарплатой в текст
sal2 = lapply(sal1, as.integer) # переводим в целочисленные значения (список)
sal = as.numeric(unlist(sal2)) # переводим в вектор чисел с плавающей точкой для дальнейших вычислений
data2["salary"] = (sal - mean(sal)) / sqrt(var(sal)) # создаем столбец salary с нормализированными данными

# Нормализация данных о возрасте
age1 = as.character(data2$o_age)
age2 = lapply(age1, as.integer)
age = as.numeric(unlist(age2))
data2["age"] = (age - mean(age)) / sqrt(var(age))

# В РМЭЗ 1 - это мужчины, 2 - женщины. 
# все, что не 1, превращаем в 0.
sex1 = as.character(data2$oh5)
data2['sex'] = sex1
data2$sex[which(data2$sex != '1')] <- 0
data2$sex[which(data2$sex == '1')] <- 1
data2$sex = as.numeric(data2$sex)

# В файле значениям 21, 22, 23 соответствуют разные уровни высшего образования. 
# Для дальнейшего исследования нам достаточо факта, что у человека есть любое высшее образование
data2["higher_educ"] = 0
data2$higher_educ[which(data2$o_educ == '21')] <- 1
data2$higher_educ[which(data2$o_educ == '22')] <- 1
data2$higher_educ[which(data2$o_educ == '23')] <- 1
data2$higher_educ = as.numeric(data2$higher_educ)


# 1 или 2 - городское населения, иначе 0
data2["status1"] = as.character(data2$status) #безопасно дастаем значения
data2["status2"] = 0
data2$status2[which(data2$status1 == '1')] <- 1
data2$status2[which(data2$status1 == '2')] <- 1
data2$status2 = as.numeric(data2$status2)

# Рабочая неделя (нормализация)
dur1 = as.character(data2$oj6.2)
dur2 = lapply(dur1, as.integer)
dur3 = as.numeric(unlist(dur2))
data2["dur"] = (dur3 - mean(dur3)) / sqrt(var(dur3))

#Семейное положение
data2["wed"] = data2$o_marst

# добавим колонку, свидетельствующую о браке wed1
data2["wed1"] = 0
data2$wed1[which(data2$wed == '2')] <- 1
data2$wed1 = as.numeric(data2$wed1)

# добавим колонку, свидетельствующую о том, что человек разведен или вдовец wed2
data2["wed2"] = 0
data2$wed2[which(data2$wed == '4')] <- 1
data2$wed2[which(data2$wed == '5')] <- 1
data2$wed2 = as.numeric(data2$wed2)

# добавим колонку, свидетельствующую о том, что человек никогда не был в браке wed3 
data2["wed3"] = 0
data2$wed3[which(data2$wed == '1')] <- 1
data2$wed3 = as.numeric(data2$wed3)

# Готовый данные для дальнейшего исследования
ready_data = select(data2, salary, age, sex, higher_educ, status2, dur, wed1, wed2, wed3)
ready_data = na.omit(ready_data)
glimpse(ready_data)

# ====== ПУНКТ 1 ========

model1 = lm(salary~age+sex+higher_educ+status2+dur+wed1+wed2+wed3, data = ready_data)
vif(model1) # проверим коэфициент вздутия дисперсии
#       age         sex     higher_educ     status2         dur        wed1        wed2        wed3 
#     1.000525    1.080417    1.037946    1.023253    1.004297    2.276957    1.819772    1.806431 
# все значения < 5 => регрессоры линейно независимы

print(summary(model1)$adj.r.squared, digits = 10) #Adjusted R-squared: 0.01344118824. Это меньше минимального значения 0.3. Модель плохо объясняет зарпалаты
# в зависимости от остальных переменных. Переменные sex, status2, dur, wed1, wed2, wed3 практически никак не влияют
# на результат (звезд нет, p-value высокое)

# ====== ПУНКТ 2 ======
# Эксперименты с нелинейными формами для вещественных параметров
# Вещественные переменные в нашей модели: salary, age, dur. 

# Поскольку после Z-нормализации данные имеют отрицательные значения,
# нам необходимо сдвинуть их в строго положительную область, 
# иначе функции логарифма и дробных степеней выдадут ошибку.
# создадим новые столбцы с обновленными значениями 
ready_data$sal_p = ready_data$salary + abs(min(ready_data$salary)) + 1.1 # прибавим значения 1.1, чтобы все прологарифмированные значения были положительны
ready_data$age_p = ready_data$age + abs(min(ready_data$age)) + 1.1
ready_data$dur_p = ready_data$dur + abs(min(ready_data$dur)) + 1.1

# Проверка логарифмов

# логарифм sal_p
m_log_sal = lm(log(sal_p) ~ age + sex + higher_educ + status2 + dur + wed1 + wed2 + wed3, data = ready_data)
vif(m_log_sal) # VIF < 5
print(summary(m_log_sal)$adj.r.squared, digits = 10) # Adjusted R-squared = 0.0134601941. Совсем немного вырос по сравнению с моделью model1

# Проверяем логарифмы регрессоров
m_log_age = lm(log(sal_p) ~ log(age_p) + sex + higher_educ + status2 + dur + wed1 + wed2 + wed3, data = ready_data)
vif(m_log_age) # VIF < 5
print(summary(m_log_age)$adj.r.squared, digits = 10) # Adjusted R-squared = 0.0134596429. Совсем немного вырос по сравнению с моделью model1

m_log_dur = lm(log(sal_p) ~ age + sex + higher_educ + status2 + log(dur_p) + wed1 + wed2 + wed3, data = ready_data)
vif(m_log_dur) # VIF < 5
print(summary(m_log_dur)$adj.r.squared, digits = 10) # Adjusted R-squared = 0.013460194. Совсем немного вырос по сравнению с моделью model1

m_log_full = lm(log(sal_p) ~ log(age_p) + sex + higher_educ + status2 + log(dur_p) + wed1 + wed2 + wed3, data = ready_data)
vif(m_log_full) # VIF < 5
print(summary(m_log_full)$adj.r.squared, digits = 10) # Adjusted R-squared = 0.0134596428. Совсем немного вырос по сравнению с моделью model1

# Логарифмирование не принесло большого результата, Adjusted R-squared действительно немного увеличился
# m_log_sal - лучшая модель

# произведение регрессоров 
m_prod = lm(log(sal_p) ~ I(age * dur) + sex + higher_educ + status2 + wed1 + wed2 + wed3, data = ready_data)
vif(m_prod) #VIF < 5
summary(m_prod) # Adjusted R-squared = 0.008521
# Произведение регрессоров оказалось крайне неэффективным для описания заработных плат. Оставляем модель m_log_sal

# Возведение в степень

# Создаем датафрейм для фиксации результатов перебора степеней salary
metrics_sal = data.frame(deg_sal = numeric(), adj_r2 = numeric())
degrees = seq(0.1, 2.0, by = 0.1) 

# Перебираем степени для salary от 0.1 до 2.0
for (s_deg in degrees) {
  temp_model_sal = lm(I(sal_p^s_deg) ~ age + sex + higher_educ + status2 + dur + wed1 + wed2 + wed3, data = ready_data)
  metrics_sal = rbind(metrics_sal, data.frame(deg_sal = s_deg, adj_r2 = summary(temp_model_sal)$adj.r.squared))
}

best_sal_combo = metrics_sal[which.max(metrics_sal$adj_r2), ]
print("Лучшая степень для salary:")
print(best_sal_combo) 
# Adjusted R-squared:  0.01345775, что хуже прошлого показателя. Логарифмическая модель оказалась лучше. Оставляем m_log_sal

# Создаем датафрейм для фиксации результатов перебора степеней регрессоров
metrics_df = data.frame(deg_age = numeric(), deg_dur = numeric(), adj_r2 = numeric())
degrees = seq(0.1, 2.0, by = 0.1) 

# Запускаем вложенный цикл для перебора всех комбинаций степеней от 0.1 до 2.0
for (a_deg in degrees) {
  for (d_deg in degrees) {
    ready_data$tmp_age = ready_data$age_p^a_deg
    ready_data$tmp_dur = ready_data$dur_p^d_deg
    
    # Расчет временной модели
    temp_model = lm(log(sal_p) ~ tmp_age + sex + higher_educ + status2 + tmp_dur + wed1 + wed2 + wed3, data = ready_data)
    
    # Сохранение Adjusted R-squared для текущей комбинации
    metrics_df = rbind(metrics_df, data.frame(deg_age = a_deg, deg_dur = d_deg, adj_r2 = summary(temp_model)$adj.r.squared))
  }
}

# Вывод комбинации с максимальным значением Adjusted R-squared
best_combo = metrics_df[which.max(metrics_df$adj_r2), ]
print(best_combo) #Adjusted R-squared= 0.01346024 при степенях deg_age=2, deg_dur=2.Это лучше предыдущей модели m_log_sal


# Построим текущую наилучшую модель
m_best = lm(log(sal_p) ~ I(age_p^2) + sex + higher_educ + status2 + I(dur_p^2) + wed1 + wed2 + wed3, data = ready_data)
vif(m_best) #VIF < 5
print(summary(m_best)$adj.r.squared, digits = 10) #0.01346023645

# ====== ПУНКТ 3 ======
# Выделение наилучшей модели из построенных

# Из предыдущих пунктов мы получили три основных модели:
# 1) Базовая линейная модель (model1): Adjusted R-squared = 0.01344118824
# 2) Модель с логарифмом salary (m_log_sal): Adjusted R-squared = 0.0134601941
# 3) Модель со степенями (m_best): Adjusted R-squared = 0.01346023645

# Как показал перебор в цикле, наивысший показатель Adjusted R-squared
# достигается при использовании логарифма зарплаты log(sal_p) и квадрата возраста I(age_p^2) и квадрата времени I(dur_p^2) 

# Оценим значимость параметров
summary(model1) #age ***, higher_educ ***, dur ***, wed3 .
summary(m_log_sal) #age ***, higher_educ ***, dur ***, wed3 .
summary(m_best) #age ***, higher_educ ***, dur ***, wed3 .

# По значимым регрессорам модели очень схожи по значимости, но так как Adjusted R-squared выше у модели m_best, поэтому будем считать ее лучшей.


# ====== ПУНКТ 4 ======
# Построение парных регрессий y = a + bx для каждого регрессора

# Возраст
pair_age = lm(log(sal_p) ~ age, data = ready_data)
summary(pair_age)
confint(pair_age, level = 0.95)["age", ] # [0.01415, 0.03223] 
# Уравнение: y = 0.206067 + 0.023194 * x
# 0 не входит в доверительный интервал. 
# Взаимосвязь между возрастом и зарплатой положительная. Статистическая гипотеза отвергнута

# Рабочие часы
pair_dur = lm(log(sal_p) ~ dur, data = ready_data)
summary(pair_dur)
confint(pair_dur, level = 0.95)["dur", ] #[0.02108743, 0.03914541 ]
# Уравнение: y = 0.206067 + 0.030116 * x
# 0 не входит в доверительный интервал. 
# Взаимосвязь между рабочим временем и зарплатой положительная. Статистическая гипотеза отвергнута

# Пол
pair_sex = lm(log(sal_p) ~ sex, data = ready_data)
summary(pair_sex)
confint(pair_sex, level = 0.95)["sex", ] #[0.0002290131, 0.0365989032 ]
# Уравнение: y = 0.197720 + 0.018414 * x
# 0 не входит в доверительный интервал. 
# Взаимосвязь между полом и зарплатой положительная. Статистическая гипотеза отвергнута


# Высшее образование
pair_educ = lm(log(sal_p) ~ higher_educ, data = ready_data)
summary(pair_educ)
confint(pair_educ, level = 0.95)["higher_educ", ]#[0.02405954, 0.06305916]
# Уравнение: y = 0.192429 + 0.043559 * x
# 0 не входит в доверительный интервал. 
# Взаимосвязь между высшим образованием и зарплатой положительная. Статистическая гипотеза отвергнута

# Тип населенного пункта
pair_status = lm(log(sal_p) ~ status2, data = ready_data)
summary(pair_status)
confint(pair_status, level = 0.95)["status2", ] #[-0.02219780, 0.01805345]
# Уравнение: y = 0.207555 - 0.002072 * x
# 0 входит в доверительный интервал. 
# Невозможно отвергнуть статистическую гипотезу. Связи нет

# Состоит в зарегистрированном браке (wed1)
pair_wed1 = lm(log(sal_p) ~ wed1, data = ready_data)
summary(pair_wed1)
confint(pair_wed1, level = 0.95)["wed1", ] #[-0.01701717, 0.01970502]
# Уравнение: y = 0.205285 + 0.001344 * x
# 0 входит в доверительный интервал. 
# Невозможно отвергнуть статистическую гипотезу. Связи нет

# Разведен / Вдовец (wed2)
pair_wed2 = lm(log(sal_p) ~ wed2, data = ready_data)
summary(pair_wed2)
confint(pair_wed2, level = 0.95)["wed2", ] #[-0.06352440, -0.01119306]
# Уравнение: y = 0.211258 -0.037359 * x
# 0 не входит в доверительный интервал. 
# Взаимосвязь между фактом развода/вдовства и зарплатой отрицательная. Статистическая гипотеза отвергнута

# Никогда не был в браке (wed3)
pair_wed3 = lm(log(sal_p) ~ wed3, data = ready_data)
summary(pair_wed3)
confint(pair_wed3, level = 0.95)["wed3", ] #[0.01226706, 0.06345953]
# Уравнение: y = 0.200522 + 0.037863 * x
# 0 не входит в доверительный интервал. 
# Взаимосвязь между отсутствием брака и зарплатой положительная. Статистическая гипотеза отвергнута

# Согласано анализу нашей модели можно сделать вывод о том, что наибольшую зарплату получают индивиды, которые:
# 1. Старшего возраста
# 2. Никогда не были в браке
# 3. Имеют высшее образование
# 4. Являются мужчинами
# 5. Работают больше часов в неделю

# ===== ПУНКТ 5 ========

# Данные для анализа:
# status2 = 1
# wed3 = 1
#
# wed2 = 1
# sex = 0
# higher_educ = 0

final_data = subset(ready_data, (status2 == 1 & wed3 == 1) | (wed2 == 1 & sex == 0 & higher_educ == 0))

test_model = lm(log(sal_p) ~ I(age_p^2) + sex + higher_educ + status2 + I(dur_p^2) + wed2, data = final_data)
summary(test_model) #Adjusted R-squared: 0.01039. Результат не такой точный, как у общей модели
vif(test_model) # VIF < 5

confint(test_model, level = 0.95)
#Единственным статистически значимым фактором в данной подгруппе оказалась переменная рабочих часов в квадрате I(dur_p^2)
#Доверительный интервал для нее составил около [0.00009, 0.00663]
#Поскольку 0 не входит в данный интервал, мы делаем вывод о наличии значимой положительной связи









