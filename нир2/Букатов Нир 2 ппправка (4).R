library(lmtest)
library(car)
data = na.omit(swiss)

# ===== ПУНКТ 1 =======

model1 = lm(Fertility ~ Catholic, data = data)
model2 = lm(Fertility ~ Agriculture, data = data)
model3 = lm(Agriculture ~ Catholic, data = data)

summary(model1) #Adjusted R-squared: 0.1976,  зависимости нет
summary(model2) #Adjusted R-squared: 0.1052,  зависимости нет
summary(model3) #Adjusted R-squared: 0.1422,  зависимости нет

# с помощью vif
model_full = lm(Infant.Mortality ~ Fertility + Catholic + Agriculture, data = data)
vif(model_full)
# Fertility    Catholic Agriculture 
# 1.330279    1.387688    1.244472 
# все коэфициенты меньше 2 => сильной связи между регрессорами нет

# ===== ПУНКТ 2 ======

summary(model_full)
# Так как Adjusted R-squared:  0.1709 < минимального порога в 0.3, что говорит нам о том, что
# модель плохая. Лишь Fertility имеет статистическую значимость (две звезды), Agriculture
# слабо объясняет десткую смертность (точка), а Catholic является незначимым фактором (звезд нет).
# Модель не оптимальная, из нее можно исключить лишние регрессоры.

# ==== ПУНКТ 3 =====

# Для введения в модель логарифмов регрессоров, необходимо, чтобы каждое значение было > 0.
min(data$Fertility) # 35
min(data$Catholic) # 2.15
min(data$Agriculture) # 1.2
# Все значения больше нуля, можем логарифмировать.

# У исходной модели model_full Adjusted R-squared = 0.1709
# Прологорифмируем модели, важно, чтобы VIF значения не превосходили 2, иначе регрессоры нельзя использовать вместе

log_model1 = lm(Infant.Mortality ~ Fertility + Agriculture + I(log(Catholic)), data = data)
vif(log_model1) #VIF в порядке 1.254040, 1.155652, 1.151991

log_model2 = lm(Infant.Mortality ~ Fertility + Catholic + I(log(Agriculture)), data = data)
vif(log_model2) #VIF в порядке 1.496085, 1.281882, 1.269262

log_model3 = lm(Infant.Mortality ~ Agriculture + Catholic + I(log(Fertility)), data = data)
vif(log_model3) #VIF в порядке 1.281403, 1.297080, 1.273018

log_model4 = lm(Infant.Mortality ~ Agriculture + I(log(Catholic)) + I(log(Fertility)), data = data)
vif(log_model4) #VIF в порядке  1.189161, 1.096869, 1.222458

log_model5 = lm(Infant.Mortality ~ Catholic + I(log(Agriculture)) + I(log(Fertility)), data = data)
vif(log_model5) #VIF в порядке 1.193480, 1.371217, 1.502112

log_model6 = lm(Infant.Mortality ~ Fertility + I(log(Agriculture)) + I(log(Catholic)), data = data)
vif(log_model6) #VIF в порядке 1.428417, 1.267361, 1.144228

log_model7 = lm(Infant.Mortality ~ I(log(Fertility)) + I(log(Agriculture)) + I(log(Catholic)), data = data)
vif(log_model7) #VIF в порядке 1.455402, 1.363074, 1.081090 

summary(log_model1) #Adjusted R-squared: 0.1789 
summary(log_model2) #Adjusted R-squared: 0.1425
summary(log_model3) #Adjusted R-squared: 0.171  
summary(log_model4) #Adjusted R-squared: 0.1832
summary(log_model5) #Adjusted R-squared: 0.1425 
summary(log_model6) #Adjusted R-squared: 0.1466
summary(log_model7) #Adjusted R-squared: 0.1521


print(max(0.1709, 0.1789, 0.1425, 0.171, 0.1832, 0.1425, 0.1466, 0.1521))
#наилучшая модель - log_model4 с Adjusted R-squared: 0.1832
#Но показатель все равно сильно ниже 0.3, что говорит о том, что в логарифмирование не подходит для конкретно этих переменных
#возьмем эту модель для дальнейших вычислений

#==== ПУНКТ 4 =====

# 1. Проверяем квадрат для Agriculture, так как в остальных регрессорах в модели log_model4 уже есть логирифмы, а log(x) ** 2 == 2log(x), что, фактически, модель не меняет
model_prod1 = lm(Infant.Mortality ~ I(Agriculture^2) + I(log(Catholic)) + I(log(Fertility)), data = data)
vif(model_prod1) #значения не превосходят 5, следовательно регрессоры можно использовать вместе

# 2. Проверяем попарные произведения
# Добавляем квадраты и произведения к логарифмам, чтобы проверить наличие более сложных нелинейных связей
model_prod2 = lm(Infant.Mortality ~ Agriculture + I(log(Catholic)) + I(log(Fertility)) + 
                       I(Agriculture * log(Catholic)), data = data)
vif(model_prod2) #есть значения vif, которые больше 5. Следовательно, наблюдается линейная зависимость
summary(model_prod2)
# чтобы устранить мультиколлинеарность, исключим регрессор Agriculture
model_prod2_fixed = lm(Infant.Mortality ~ I(log(Catholic)) + I(log(Fertility)) + 
                         I(Agriculture * log(Catholic)), data = data)
vif(model_prod2_fixed) 
# Теперь все значения VIF меньше 5. Мультиколлинеарность устранена


model_prod3 = lm(Infant.Mortality ~ Agriculture + I(log(Catholic)) + I(log(Fertility)) + 
                       I(Agriculture * log(Fertility)), data = data)
vif(model_prod3) #есть значения vif, которые больше 5. Следовательно, наблюдается линейная зависимость

# чтобы устранить мультиколлинеарность, исключим регрессор Agriculture
model_prod3_fixed = lm(Infant.Mortality ~ I(log(Catholic)) + I(log(Fertility)) + 
                         I(Agriculture * log(Fertility)), data = data)
vif(model_prod3_fixed) 
# Теперь все значения VIF меньше 5. Мультиколлинеарность устранена

model_prod4 = lm(Infant.Mortality ~ Agriculture + I(log(Catholic)) + I(log(Fertility)) + 
                       I(log(Catholic) * log(Fertility)), data = data)
vif(model_prod4) #есть значения vif, которые больше 5. Следовательно, наблюдается линейная зависимость

# чтобы устранить мультиколлинеарность, исключим регрессор I(log(Catholic))
model_prod4_fixed = lm(Infant.Mortality ~ Agriculture + I(log(Fertility)) + 
                         I(log(Catholic) * log(Fertility)), data = data)
vif(model_prod4_fixed) 
# Теперь все значения VIF меньше 5. Мультиколлинеарность устранена

summary(model_prod1)$adj.r.squared # 0.2163092
summary(model_prod2_fixed)$adj.r.squared # 0.2946543
summary(model_prod3_fixed)$adj.r.squared # 0.184795
summary(model_prod4_fixed)$adj.r.squared # 0.1804648


# Наилучшая модель - model_prod2_fixed, ее Adjusted R-squared 0.2946543, это лучше модели логарифмической (0.1832)

# ==== ПУНКТ 5 =====

# Наилучшая модель - model_prod2_fixed с регрессорами I(log(Catholic)), I(log(Fertility)), I(Agriculture * log(Catholic))

model21 = lm(Infant.Mortality ~ I(log(Catholic)), data = data)
model22 = lm(Infant.Mortality ~ I(log(Fertility)), data = data)
model23 = lm(Infant.Mortality ~ I(Agriculture * log(Catholic)), data = data)

summary(model21)
# y = 18.6565 + 0.4402 * log(x) Переменная x не значима (звезд нет).
# Статистически значимая взаимосвязь не обнаружена

summary(model22)
# y = -5.445  + 5.997  * log(x) Связь Infant.Mortality с I(log(Fertility)) значима (**)
# Коэфициент b > 0, следовательно, связь положительная

summary(model23)
# y = 19.84 + 0.0006763 * x
# Переменная x не значима, Статистическая значимая взаимосвязь не обнаружена.

# 2.2 Доверительные интервалы 

# Наилучшая модель из предыдущих пунктов model_prod2_fixed

help(swiss)
summary(model_prod2_fixed)
#Cтепени свободы = 47 - 4 = 43

qt(0.975, 43)# 2.016692 - t-критерий

#доверительный интервал для I(log(Catholic)): 
1.341154 - 0.428440 * 2.016692 #0.4771225
1.341154 + 0.428440 * 2.016692  #2.205186
#[0.4771225; 2.205186]
# 0 не попадает в доверительный интервал. Отвергаем статистическую гипотезу о том, что коэффициент равен 0

#доверительный интервал для I(log(Fertility)):
8.154744 - 2.069050 * 2.016692 # 3.982107
8.154744 + 2.069050 * 2.016692 # 12.32738
#[3.982107; 12.32738]
# 0 не попадает в доверительный интервал. Отвергаем статистическую гипотезу о том, что коэффициент равен 0

#доверительный интервал для I(Agriculture * log(Catholic)): 
-0.017580  - 0.005347 *2.016692 # -0.02836325
-0.017580  + 0.005347 *2.016692 # -0.006796748
#[-0.02836325; -0.006796748]
# 0 не попадает в доверительный интервал. Отвергаем статистическую гипотезу о том, что коэффициент равен 0

#прогноз
# найдем подходящий набор значений регрессоров близкие к средним
summary(swiss$Fertility) #70

summary(swiss$Agriculture) #50

summary(swiss$Catholic) #40

new.data = data.frame(Agriculture = 50, Catholic = 40, Fertility = 70)

predict(model_prod2_fixed, new.data, interval = "confidence")
# Результат выполнения команды:
#       fit      lwr      upr
#1     20.57733 19.72455 21.43011

# Точечный прогноз детской смертности для заданных параметров составляет около 20.58.
# С вероятностью 95% среднее значение смертности с такими 
# характеристиками будет находиться в диапазоне [19.72; 21.43].


# ПУНКТ 4
# Степени свободы для парной регрессии: df = 47 - 2 = 45
qt(0.975, 45)  # 2.014103

model24 = lm(Infant.Mortality ~ Fertility, data = na.omit(swiss))
summary(model24)
qt(0.975, 45)#2.014103
0.09713 - 0.03160 * 2.0141 # 0.03348
0.09713 + 0.03160 * 2.0141 # 0.16078
# [0.03348; 0.16078]
#выявленная связь между объясняемой переменной и регрессором положительная (**)
# 0 не входит в интервал; b > 0


model25 = lm(Infant.Mortality ~ Catholic, data = na.omit(swiss))
summary(model25)
0.01226 - 0.01025 * 2.0141 # -0.00838
0.01226 + 0.01025 * 2.0141 # 0.03290
# [-0.00838; 0.03290]
#выявленная связь между объясняемой переменной и регрессором отсутствует (звезд нет), 0 входит в интервал

model26 = lm(Infant.Mortality ~ Agriculture, data = na.omit(swiss))
summary(model26)
-0.007805 - 0.019083 * 2.0141 # -0.04624
-0.007805 + 0.019083 * 2.0141 # 0.03063
# [-0.04624; 0.03063]
#выявленная связь между объясняемой переменной и регрессором отсутствует (звезд нет), 0 входит в интервал

#выявленная связь между объясняемой переменной и регрессором отсутствует