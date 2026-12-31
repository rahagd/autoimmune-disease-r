# مشروع: التنبؤ بأمراض المناعة الذاتية
# ملاحظة: البيانات محاكاة لأغراض تعليمية وليست لمرضى حقيقيين

# ===== الخطوة 1: توليد البيانات =====
set.seed(123)
n <- 75   # عدد الأشخاص في كل مجموعة
groups <- c("Healthy", "RA", "SLE", "MS")  # سليم، روماتويد، ذئبة، تصلب متعدد

make_group <- function(g, age, female, crp, esr, vitd, ana, ccp) {
  data.frame(
    diagnosis = g,
    age       = round(pmin(pmax(rnorm(n, age, 10), 18), 75)),
    sex       = sample(c("Female", "Male"), n, TRUE, c(female, 1 - female)),
    bmi       = round(rnorm(n, 26, 4), 1),
    crp       = round(rlnorm(n, log(crp), 0.5), 1),
    esr       = round(pmax(rnorm(n, esr, 9), 2)),
    vitamin_d = round(pmax(rnorm(n, vitd, 7), 4), 1),
    ana       = ifelse(runif(n) < ana, "Positive", "Negative"),
    anti_ccp  = ifelse(runif(n) < ccp, "Positive", "Negative")
  )
}

data <- rbind(
  make_group("Healthy", 38, 0.55,  2, 10, 30, 0.08, 0.02),
  make_group("RA",      50, 0.72, 15, 38, 22, 0.35, 0.70),
  make_group("SLE",     33, 0.88,  7, 34, 18, 0.95, 0.08),
  make_group("MS",      35, 0.70,  3, 15, 20, 0.22, 0.03)
)
data$diagnosis <- factor(data$diagnosis, levels = groups)
data$sex       <- factor(data$sex)
data$ana       <- factor(data$ana)
data$anti_ccp  <- factor(data$anti_ccp)

write.csv(data, "autoimmune_data.csv", row.names = FALSE)

# ===== الخطوة 2: فحص البيانات =====
str(data)
head(data)
colSums(is.na(data))

# ===== الخطوة 3: الإحصاء الوصفي =====
summary(data)
vars <- c("age", "bmi", "crp", "esr", "vitamin_d")

aggregate(data[vars], list(group = data$diagnosis), mean)
aggregate(data[vars], list(group = data$diagnosis), median)
aggregate(data[vars], list(group = data$diagnosis), sd)

table(data$diagnosis, data$sex)
round(prop.table(table(data$diagnosis, data$ana), 1) * 100, 1)
round(prop.table(table(data$diagnosis, data$anti_ccp), 1) * 100, 1)

# ===== الخطوة 4: الرسوم =====
hist(data$esr, main = "ESR distribution", xlab = "ESR", col = "lightblue")
boxplot(esr ~ diagnosis, data, col = "orange", main = "ESR by diagnosis")
boxplot(log(crp) ~ diagnosis, data, col = "pink", main = "log CRP by diagnosis")
boxplot(vitamin_d ~ diagnosis, data, col = "lightgreen", main = "Vitamin D")

# ===== الخطوة 5: ANOVA =====
# نرفض تساوي المتوسطات إذا p < 0.05
run_anova <- function(formula) {
  cat("\n=====", deparse(formula), "=====\n")
  model <- aov(formula, data = data)
  print(summary(model))
  print(shapiro.test(residuals(model)))     # التوزيع الطبيعي
  print(bartlett.test(formula, data = data))  # تجانس التباين
  print(oneway.test(formula, data = data))  # Welch
  print(TukeyHSD(model))                    # أي المجموعات تختلف
}

run_anova(esr ~ diagnosis)
run_anova(log(crp) ~ diagnosis)
run_anova(vitamin_d ~ diagnosis)

# ===== الخطوة 6: التنبؤ =====
library(nnet)
train_id <- unlist(lapply(split(seq_len(nrow(data)), data$diagnosis),
                          function(i) sample(i, round(0.7 * length(i)))))
train <- data[train_id, ]
test  <- data[-train_id, ]

model <- multinom(diagnosis ~ age + sex + bmi + log(crp) + esr +
                    vitamin_d + ana + anti_ccp, data = train, maxit = 500)

pred <- predict(model, test)
cm <- table(Actual = test$diagnosis, Predicted = pred)
cm
cat("Accuracy:", round(sum(diag(cm)) / sum(cm) * 100, 1), "%\n")
round(diag(cm) / rowSums(cm) * 100, 1)   # الحساسية لكل مجموعة
write.csv(data, file.path(Sys.getenv("USERPROFILE"), "Downloads", "autoimmune_data.csv"), row.names = FALSE)
