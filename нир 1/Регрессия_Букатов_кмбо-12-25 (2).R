library("lmtest")
data(swiss)

# Среднее (Mean)
mean_agri <- mean(swiss$Agriculture)
mean_exam <- mean(swiss$Examination)
mean_cath <- mean(swiss$Catholic)

# Дисперсия 
var_agri <- var(swiss$Agriculture)
var_exam <- var(swiss$Examination)
var_cath <- var(swiss$Catholic)

# СКО 
sd_agri <- sd(swiss$Agriculture)
sd_exam <- sd(swiss$Examination)
sd_cath <- sd(swiss$Catholic)


print(paste("Agriculture: Mean =", mean_agri, "Var =", var_agri, "SD =", sd_agri))
print(paste("Examination: Mean =", mean_exam, "Var =", var_exam, "SD =", sd_exam))
print(paste("Catholic: Mean =", mean_cath, "Var =", var_cath, "SD =", sd_cath))


model_exam = lm(Agriculture ~ Examination, data = swiss)
model_cath = lm(Agriculture ~ Catholic, data = swiss)


plot(swiss$Examination, swiss$Agriculture, 
     main="Зависимость Agriculture от Examination",
     xlab="Результаты экзаменов (%)", ylab="Сельское хозяйство (%)")
abline(model_exam, col="blue")


plot(swiss$Catholic, swiss$Agriculture, 
     main="Зависимость Agriculture от Catholic",
     xlab="кол-во католиков (%)", ylab="Сельское хозяйство (%)")
abline(model_cath, col="red")


summary(model_exam)
summary(model_cath)
# Ответ на вопрос 3
# По коэффициенту детерминации R^2 график зависимости Agriculture от Examination 
# имеет среднюю точность -  0.4713 или 47.13%, что выше порога отсутсвия связи 30%,
# но ниже идеальных 80%. 

# По коэффициенту детерминации R^2 график зависимости Agriculture от Catholic 
# имеет низкую точность -  0.1609 или 16.09%, что ниже порога отсутствия связи 30%,

# Уровень образования призывников является гораздо более значимым и надежным фактором для
# описания доли аграрного сектора в провинциях Швейцарии, чем религиозная принадлежность.

# ответ на вопрос 4

# 1. Анализ модели Agriculture от Catholic:
# Взаимосвязь существует. 
# В выводе модели у регрессора Catholic стоят две звездочки (**), что соответствует p-value = 0.0052.
# Связь положительная (коэффициент Estimate = 0.218). 
# Это означает, что с ростом доли католического населения в провинции увеличивается и доля занятых в сельском хозяйстве.

# 2. Анализ модели Agriculture от Examination:
# Взаимосвязь существует.
# У регрессора Examination стоят три звездочки (***), значение p-value стремится к нулю (9.95e-08).
# Связь отрицательная (коэффициент Estimate = -1.954). 
# Это означает, что чем выше результаты армейских экзаменов у призывников, тем ниже доля занятых в аграрном секторе.
