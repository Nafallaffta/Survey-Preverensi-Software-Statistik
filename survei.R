library(openxlsx)
data <- read.xlsx(choose.files())
head(data)

# ---- SHAPIRO NORMALITY TEST ----

shapiro.test(data$R_PEU)
shapiro.test(data$P_PEU)

shapiro.test(data$R_ATU)
shapiro.test(data$P_ATU)

# ---- Uji Homogenitas Varians (Levene Test) ----

library(car)

# For PEU
group_peu <- factor(rep(c("R","Python"), each = nrow(data)))
values_peu <- c(data$R_PEU, data$P_PEU)

leveneTest(values_peu ~ group_peu)


# For ATU
group_atu <- factor(rep(c("R","Python"), each = nrow(data)))
values_atu <- c(data$R_ATU, data$P_ATU)

leveneTest(values_atu ~ group_atu)

# ---- Uji t Independen) ----
#PEU
t.test(data$R_PEU, data$P_PEU,
       paired = FALSE,
       var.equal = FALSE)   # ubah sesuai hasil Levene

#Uji t untuk ATU
t.test(data$R_ATU, data$P_ATU,
       paired = FALSE,
       var.equal = FALSE)   # ubah sesuai asumsi

# ---- Jika Asumsi Normalitas Tidak Terpenuhi ----
#PEU
wilcox.test(data$R_PEU, data$P_PEU,
            paired = TRUE,
            exact = FALSE)

#ATU
wilcox.test(data$R_ATU, data$P_ATU,
            paired = TRUE,
            exact = FALSE)

wilcox.test(data$R_ATU, data$P_ATU,
            paired = TRUE,
            exact = FALSE,
            conf.int = TRUE)


