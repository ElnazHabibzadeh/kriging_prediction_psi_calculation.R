r
# ============================================
# Kriging Prediction: Psi Matrix Calculation
# پیش‌بینی کریجینگ: محاسبه ماتریس Psi
۲۲
# ============================================

# ایجاد ماتریس psi (همبستگی‌ها بین نقاط جدید و نقاط نمونه)
psi <- matrix(0, k, n)

# محاسبه psi برای هر متغیر
for (i in 1:nvar) {
  # ایجاد تمام جفت‌های ممکن بین نقاط نمونه و نقاط جدید
  tmp <- expand.grid(AX[, i], x[, i])
  
  if (object$types[i] == "factor") {
    # برای متغیرهای فاکتور: استفاده از فاصله همینگ
    tmp <- as.numeric(tmp[, 1] != tmp[, 2])^p[i]
  } else {
    # برای متغیرهای عددی: استفاده از فاصله قدرمطلق
    tmp <- abs(tmp[, 1] - tmp[, 2])^p[i]
  }
  
  # جمع‌زدن تاثیر همه متغیرها
  psi <- psi + theta[i] * matrix(tmp, k, n, byrow = TRUE)
}

# اعمال تابع نمایی برای تبدیل به همبستگی
psi <- exp(-psi)

# محاسبه مقدار پیش‌بینی f
f <- mu + as.numeric(psi %*% (Psinv %*% yonemu))
