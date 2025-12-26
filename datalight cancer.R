library(sjmisc)
library(Hmisc)
library(rms)
library(tidyverse)
library(lubridate)
library(cowplot)
library(ggsci)
library(survival)
library(survminer)
library(plyr)
library(Rmisc)
library(scales)
library(ggplot2)
library(dplyr)
library(tidyr)
library(ggplot2)
library(survival)
library(rms)
library(gridExtra)
cancer.registry <- read.csv("D:/light-cancer/data/cancer.registry.csv")
colnames(cancer.registry)
ukb.acti.HDC1015 <- read.csv("D:/light-cancer/ukb.acti.HDC1015.csv")
colnames(df_selected)
df_selected <- ukb.acti.HDC1015[, c(1:2, 177:344, 459:570)]
df_selected <- df_selected %>% 
  filter(!is.na(start.time.of.wear90010))
data.DNlightduration.total100 <- read.csv("D:/light-cancer/DN light duration intensity 1002/data.DNlightduration.total1002.csv")
combined_summary_table <- read.csv("D:/light-cancer/data/combined_summary_table.csv")
light.cancer<-merge(light.cancer,combined_summary_table, by="eid")
write.csv(light.cancer, "light.cancer.csv", row.names = FALSE)
light.cancer<-read.csv("D:/light-cancer/data/light.cancer.csv")
photoPheno<-read.csv("D:/light-cancer/data/photoPheno.csv")
colnames(photoPheno)
light.cancer <- read.csv("D:/light-cancer/data/light.cancer.incidence.csv")
colnames(light.cancer)
df_selected <- light.cancer[, c(1:3, 11:35, 76:372, 477:482)]
night.light<- light.cancer[, c(1, 483:484)]
light.cancer1025 <- merge(df_selected,photoPheno, by = "eid", all.x = TRUE)
colnames(light.cancer1025)
colnames(imputated_combined0705)
finalnumber<-imputated_combined0705[, c(1,4)]
light.cancer1025<-merge(night.light,light.cancer1025, by = "eid", all.x = TRUE)
light.cancer1025 <- unique(light.cancer1025)
light.cancer1025 <- merge(finalnumber, light.cancer1025, by = "eid")
library(dplyr)
light.cancer1025 <- light.cancer1025 %>%
  distinct(eid, .keep_all = TRUE)
write.csv(light.cancer1025, "light.cancer1025.csv", row.names = FALSE)
C.ICD10.format <- read.csv("D:/Circadian/HDC updated58082 202405/C.ICD10.format20240829.csv")
colnames(C.ICD10.format)
HDC.df34.covariates1469<-read.csv("D:/Circadian/ukb crar mortality/data updated events/HDC.df34.covariates1469.csv")
colnames(HDC.df34.covariates1469)
#Select covariates
# select variables columns ------------------------------------------------
Covariates <-HDC.df34.covariates1469[,c(1:2, 1440:1469)]
Covariates<-HDC.df34.covariates1469[,c(1:2, 1440:1469)]
light.cancer1025<-merge(light.cancer1025, Covariates, by = "eid", all.x = TRUE)
codes1 <- c(8140, 8141, 8143, 8144, 8145, 8190, 8200, 8201, 8210, 
            8211, 8213, 8214, 8215, 8220, 8221, 8230, 8231, 8260, 
            8261, 8262, 8263, 8310, 8410, 8480, 8481, 8482, 8490, 
            8550, 8551, 8570, 8571, 8572, 8573, 8574, 8576) #Adenocarcinoma
codes2 <- c(8050, 8052, 8070, 8071, 8072, 8073, 8074, 8075, 8076, 8078, 8083, 8084)#Squamous cell carcinoma (SCC)
codes3 <- c(8170, 8171, 8172, 8173, 8174, 8175)#Hepatocellular carcinoma (HCC)
codes4 <- c(8150, 8151, 8153, 8155, 8240, 8246, 9591)#Pancreas Any except 8150, 8151, 8153, 8155, 8240, 8246, 9591
codes5 <- c(8720, 8721, 8722, 8723, 8728, 8730, 8740, 8741, 8742, 8743, 8744, 8745, 8746, 8761, 8770, 8772, 8773, 8774, 8780)#Melanoma skin  
codes6 <- c(8312) #Renal cell carcinoma (RCC)
codes7 <- c(9380, 9381, 9382, 9390, 9391, 9392, 9393, 9395, 9400, 9401, 9411, 9420, 9423, 9424, 9425, 9430, 9440, 9441, 9442, 9450, 9451, 9460, 9470, 9471, 9472, 9473, 9474, 9480)#Glioma
codes8 <- c(9590, 9591, 9596, 9597, 9670, 9671, 9673, 9675, 9678, 9679, 9680, 9684, 9687, 9688, 9689, 9690, 9691, 9695, 9698, 9699, 9700, 9701, 9702, 9705, 9708, 9709, 9712, 9714, 9716, 9717, 9718, 9719, 9726, 9727, 9728, 9729, 9731, 9732, 9733, 9734, 9735, 9737, 9738, 9760, 9761, 9764, 9820, 9823, 9826, 9827, 9831, 9832, 9833, 9834, 9835, 9836, 9837, 9940, 9948)#Non-Hodgkin lymphoma
codes9 <- c(9678, 9679, 9680, 9684, 9688, 9712, 9735, 9737, 9738) #Diffuse large B-cell lymphoma (DLBCL)
codes10 <- c(9690, 9691, 9695, 9698)#Follicular lymphoma (FL)
codes11 <- c(9670, 9823)#Chronic lymphocytic leukemia/Small lymphocytic lymphoma (CLL/SLL)
codes12 <- c(9689, 9699, 9760, 9764)#Marginal-zone lymphoma (MZL) 
C.ICD10.format$ICD10.histology.12gp[C.ICD10.format$cancer.registry.ICD10.histology %in% codes1]<- 1 #Adenocarcinoma
C.ICD10.format$ICD10.histology.12gp[C.ICD10.format$cancer.registry.ICD10.histology %in% codes2]<- 2 #Squamous cell carcinoma (SCC)
C.ICD10.format$ICD10.histology.12gp[C.ICD10.format$cancer.registry.ICD10.histology %in% codes3]<- 3 #Hepatocellular carcinoma (HCC)
C.ICD10.format$ICD10.histology.12gp[C.ICD10.format$cancer.registry.ICD10.histology %in% codes4]<- 4 #Pancreas
C.ICD10.format$ICD10.histology.12gp[C.ICD10.format$cancer.registry.ICD10.histology %in% codes5]<- 5 #Melanoma skin 
C.ICD10.format$ICD10.histology.12gp[C.ICD10.format$cancer.registry.ICD10.histology %in% codes6]<- 6 #Renal cell carcinoma (RCC) 
C.ICD10.format$ICD10.histology.12gp[C.ICD10.format$cancer.registry.ICD10.histology %in% codes7]<- 7 #Glioma
C.ICD10.format$ICD10.histology.12gp[C.ICD10.format$cancer.registry.ICD10.histology %in% codes8]<- 8 #Non-Hodgkin lymphoma
C.ICD10.format$ICD10.histology.12gp[C.ICD10.format$cancer.registry.ICD10.histology %in% codes9]<- 9 #Diffuse large B-cell lymphoma (DLBCL)
C.ICD10.format$ICD10.histology.12gp[C.ICD10.format$cancer.registry.ICD10.histology %in% codes10]<- 10 #Follicular lymphoma (FL)
C.ICD10.format$ICD10.histology.12gp[C.ICD10.format$cancer.registry.ICD10.histology %in% codes11]<- 11 #Chronic lymphocytic leukemia/Small lymphocytic lymphoma (CLL/SLL)
C.ICD10.format$ICD10.histology.12gp[C.ICD10.format$cancer.registry.ICD10.histology %in% codes12]<- 12 #Marginal-zone lymphoma (MZL) 
C.ICD10.format$ICD10.histology.12gp[is.na(C.ICD10.format$cancer.registry.ICD10.histology)] <- 13
C.ICD10.format$ICD10.histology.12gp[is.na(C.ICD10.format$ICD10.histology.12gp)] <- 13
frq(C.ICD10.format$ICD10.histology.12gp)
#change data characteristic 
light.cancer1025$age.acti <- as.numeric(light.cancer1025$age.acti)
light.cancer1025$sex31 <- as.numeric(light.cancer1025$sex31)
light.cancer1025$ethnic.white21000.2gp <- as.numeric(light.cancer1025$ethnic.white21000.2gp)
light.cancer1025$townsend.deprivation.index189 <- as.numeric(light.cancer1025$townsend.deprivation.index189)
light.cancer1025$assessment.centre54 <- factor(light.cancer1025$assessment.centre54)
light.cancer1025$Final_Education_FULL <- as.numeric(light.cancer1025$Final_Education_FULL)
light.cancer1025$Depression.comorbidities.FINAL <- as.numeric(light.cancer1025$Depression.comorbidities.FINAL)
light.cancer1025$Hypertension.comorbidities.FINAL <- as.numeric(light.cancer1025$Hypertension.comorbidities.FINAL)
light.cancer1025$Diabetes.comorbidities.FINAL <- as.numeric(light.cancer1025$Diabetes.comorbidities.FINAL)
light.cancer1025$start.time.of.wear90010.season <- as.numeric(light.cancer1025$start.time.of.wear90010.season)
light.cancer1025$Final_Healthy_diet_score_FULL <- as.numeric(light.cancer1025$Final_Healthy_diet_score_FULL)
light.cancer1025$Final_Smoking_status_FULL <- as.numeric(light.cancer1025$Final_Smoking_status_FULL)
light.cancer1025$Final_Alcohol_frequency_categories_FULL <- as.numeric(light.cancer1025$Final_Alcohol_frequency_categories_FULL)
light.cancer1025$Final_BMI_categories_FULL <- as.numeric(light.cancer1025$Final_BMI_categories_FULL)
light.cancer1025$Social.Network.Index3gp <- as.numeric(light.cancer1025$Social.Network.Index3gp)
light.cancer1025$MVPA1005M400.Weekly.0.23 <- as.numeric(light.cancer1025$MVPA1005M400.Weekly.0.23)
light.cancer1025$CVDs.comorbidities.Baseline <- as.numeric(light.cancer1025$CVDs.comorbidities.Baseline)
light.cancer1025$imputed_daylight_lux <- as.numeric(light.cancer1025$imputed_daylight_lux)
light.cancer1025$night.light <- as.numeric(light.cancer1025$night.light)
light.cancer1025$photoperiod <- as.numeric(light.cancer1025$photoperiod)
light.cancer1025$MVPA1005M400.Weekly.0.23 <- as.numeric(light.cancer1025$MVPA1005M400.Weekly.0.23)
light.cancer1025$acc_sleep_eff_AD_mn <- as.numeric(light.cancer1025$acc_sleep_eff_AD_mn)
colnames(light.cancer1025)

# sleep duration (<7, 7-8, >8 hours)
summary(light.cancer1025$acc_sleep_dur_AD_mn)
acc_sleep_dur_AD_mn.3gp <- rec(light.cancer1025$acc_sleep_dur_AD_mn, rec = "NA=NA; min:6.9999999=1; 7.0000000:8.0000000=2; 8.0000001:max = 3")
light.cancer1025$acc_sleep_dur_AD_mn.3gp <- acc_sleep_dur_AD_mn.3gp
frq(light.cancer1025$acc_sleep_dur_AD_mn.3gp)
# sleep midpoint 
hist(light.cancer1025$acc_sleep_midp_AD_mn)
summary(light.cancer1025$acc_sleep_midp_AD_mn)
acc_sleep_midp_AD_mn.3gp <- rec(light.cancer1025$acc_sleep_midp_AD_mn, rec = "NA=NA; min:26.5000=1; 26.5001:27.5000=2; 27.5001:max = 3")
light.cancer1025$acc_sleep_midp_AD_mn.3gp <- acc_sleep_midp_AD_mn.3gp
frq(light.cancer1025$acc_sleep_midp_AD_mn.3gp)

light.cancer1025 <- light.cancer1025[!is.na(light.cancer1025$nightlightAverage.imputedPhot), ]
summary(light.cancer1025$nightlightAverage.imputedPhot)
histogram(light.cancer1025$nightlightAverage.imputedPhot)
library(dplyr) 
describe(light.cancer1025$nightlightAverage.imputedPhot)
hist(light.cancer1025$nightlightAverage.imputedPhot, freq=T, col = "#C2DCBF",  ylim = c(0,40000), xlim = c(0, 1000), breaks = 100)
library(ggplot2)
ggplot(light.cancer1025, aes(nightlightAverage.imputedPhot))+
  geom_histogram(binwidth = 0.01, fill="gray50")
describe(light.cancer1025$nightlightAverage.imputedPhot)
summary(light.cancer1025$nightlightMedian.imputedPhot)
histogram(light.cancer1025$nightlightMedian.imputedPhot)
describe(light.cancer1025$daylightAverage.imputedPhot)
hist(light.cancer1025$daylightAverage.imputedPhot, freq=T, col = "#C2DCBF",  ylim = c(0,5000), xlim = c(0, 5000), breaks = 100)
library(ggplot2)
ggplot(light.cancer1025, aes(daylightAverage.imputedPhot))+
  geom_histogram(binwidth = 0.01, fill="gray50")
describe(light.cancer1025$daylightAverage.imputedPhot)
summary(light.cancer1025$daylightMedian.imputedPhot)
histogram(light.cancer1025$daylightMedian.imputedPhot)
library(dplyr) 
describe(light.cancer1025$daylightMedian.imputedPhot)
hist(light.cancer1025$daylightMedian.imputedPhot, freq=T, col = "#C2DCBF",  ylim = c(0,30000), xlim = c(0, 1000), breaks = 100)
library(ggplot2)
ggplot(light.cancer1025, aes(daylightMedian.imputedPhot))+
  geom_histogram(binwidth = 0.01, fill="gray50")
describe(light.cancer1025$daylightMedian.imputedPhot)
colnames(light.cancer1025)
familyhistory.cancer <- read.csv("D:/light-cancer/familyhistory.cancer.csv")
light.cancer1025<-merge(light.cancer1025, familyhistory.cancer, by="eid",all.x = TRUE)

frq(light.cancer1025$SW_history)

#1.Day light and cancer incidence 
lower_bound <- Q1 - 1.5 * IQR_value
upper_bound <- Q3 + 1.5 * IQR_value
# 找出极端值
extreme_values <- light.cancer1025$daylightAverage.imputedPhot < lower_bound | light.cancer1025$daylightAverage.imputedPhot > upper_bound
# 删除极端值
light.cancer1025day.average <- light.cancer1025[!extreme_values, ]
# 定义一个可循环的函数，动态生成HR图
plot_hr_model <- function(fu_var, incidental_var, data, y_label) {
  
  # 计算 medianCutoff
  daylightAverage.imputedPhot.medianCutoff <- quantile(data$daylightAverage.imputedPhot, 0.50)
  
  # 设置 datadist
  dd <- datadist(data)
  options(datadist = 'dd')
  dd$limits$daylightAverage.imputedPhot[2] <- daylightAverage.imputedPhot.medianCutoff
  
  # 拟合模型 1
  fit.agesex <- cph(Surv(data[[fu_var]], data[[incidental_var]]) ~ 
                      rcs(daylightAverage.imputedPhot, 4) + age.acti + sex31, 
                    data = data)
  HR.agesex <- Predict(fit.agesex, daylightAverage.imputedPhot, fun = exp, ref.zero = TRUE)
  
  # 拟合模型 2
  fit.agesexOthers <- cph(Surv(data[[fu_var]], data[[incidental_var]]) ~ 
                            rcs(daylightAverage.imputedPhot, 4) + age.acti + sex31 + ethnic.white21000.2gp + 
                            townsend.deprivation.index189 + assessment.centre54 + Final_Education_FULL + 
                            Final_Healthy_diet_score_FULL + Final_Smoking_status_FULL + 
                            Final_Alcohol_frequency_categories_FULL + Final_BMI_categories_FULL + 
                            photoperiod + MVPA1005M400.Weekly.0.23 + acc_sleep_eff_AD_mn, 
                          data = data)
  HR.agesexOthers <- Predict(fit.agesexOthers, daylightAverage.imputedPhot, fun = exp, ref.zero = TRUE)
  
  # 创建绘图
  p1 <- ggplot() + 
    geom_line(data = HR.agesex, aes(x = daylightAverage.imputedPhot, y = yhat, color = "Model 1"), size = 1.2) +
    geom_line(data = HR.agesexOthers, aes(x = daylightAverage.imputedPhot, y = yhat, color = "Model 2"), size = 1.2) +
    geom_ribbon(data = HR.agesex, aes(x = daylightAverage.imputedPhot, ymin = lower, ymax = upper), alpha = 0.2, fill = "#D13") +
    geom_ribbon(data = HR.agesexOthers, aes(x = daylightAverage.imputedPhot, ymin = lower, ymax = upper), alpha = 0.2, fill = "#08c2f5") +
    geom_hline(yintercept = 1, color = "black", size = 1) +
    geom_vline(xintercept = daylightAverage.imputedPhot.medianCutoff, color = "red", linetype = "dashed", size = 1) +
    labs(x = "Day light Average", y = y_label, color = "Model") +  # 动态设置 y 轴标签
    scale_x_continuous(
      limits = c(daylightAverage.imputedPhot.medianCutoff, 1500), 
      breaks = c(daylightAverage.imputedPhot.medianCutoff, 1250,1500),
      labels = scales::label_number(accuracy = 1)  # 使用 label_number 控制数字格式，不带逗号
    ) + 
    scale_y_continuous(limits = c(0.5, 1.5), breaks = seq(0.5, 1.5, 0.5)) +
    scale_color_manual(values = c("Model 1" = "#D13", "Model 2" = "#08c2f5")) +
    theme_minimal(base_size = 16) +
    theme(
      legend.position = "top", 
      plot.title = element_text(hjust = 0.5, size = 18, face = "bold"),
      axis.title = element_text(size = 14),
      axis.text = element_text(size = 12),
      axis.line = element_line(size = 1, color = "black"),  # 显示X轴和Y轴
      axis.ticks.x = element_line(size = 1, color = "black"),  # X轴刻度
      axis.ticks.y = element_line(size = 1, color = "black"),  # Y轴刻度
      panel.grid.major = element_blank(),  # 禁用主网格线
      panel.grid.minor = element_blank()  # 禁用次网格线
    )
  
  # 返回绘图
  return(p1)
}
# 定义不同的FU变量和Incidental变量组合
variable_combinations <- list(
  list(fu_var = "FUduration.acti.Cancers.HDC.ICD10", incidental_var = "Incidental.acti.Cancers.HDC.ICD10", y_label = "HR for Cancers"),
  list(fu_var = "FUduration.acti.ColorectalCancer.HDC.ICD10", incidental_var = "Incidental.acti.ColorectalCancer.HDC.ICD10", y_label = "HR for Colorectal Cancer"),
  list(fu_var = "FUduration.acti.Gastrointestinal.HDC.ICD10", incidental_var = "Incidental.acti.Gastrointestinal.HDC.ICD10", y_label = "HR for Gastrointestinal"),
  list(fu_var = "FUduration.acti.LungCancer.HDC.ICD10", incidental_var = "Incidental.acti.LungCancer.HDC.ICD10", y_label = "HR for Lung Cancer"),
  list(fu_var = "FUduration.acti.Colon.HDC.ICD10", incidental_var = "Incidental.acti.Colon.HDC.ICD10", y_label = "HR for Colon Cancer"),
  list(fu_var = "FUduration.acti.Lymphatictissue.HDC.ICD10", incidental_var = "Incidental.acti.Lymphatictissue.HDC.ICD10", y_label = "HR for Lymphatictissue Cancer"),
  list(fu_var = "FUduration.acti.BreastCancer.HDC.ICD10", incidental_var = "Incidental.acti.BreastCancer.HDC.ICD10", y_label = "HR for Breast Cancer"),
  list(fu_var = "FUduration.acti.Oesophagus.HDC.ICD10", incidental_var = "Incidental.acti.Oesophagus.HDC.ICD10", y_label = "HR for Oesophagus Cancer"))
# 创建图形列表
plot_list <- lapply(variable_combinations, function(vars) {
  plot_hr_model(vars$fu_var, vars$incidental_var, light.cancer1025day.average, vars$y_label)
})
# 将图形排列为一行四列
combined_plot <- grid.arrange(grobs = plot_list, ncol = 4, nrow = 4)
# 保存图形为PDF文件
ggsave("daylight.average-cancer incidence4.pdf", combined_plot, width = 20, height = 20, dpi = 600)




#Night light and Cancer incidence
lower_bound <- Q1 - 1.5 * IQR_value
upper_bound <- Q3 + 1.5 * IQR_value
# 找出极端值
extreme_values <- light.cancer1025$nightlightAverage.imputedPhot < lower_bound | light.cancer1025$nightlightAverage.imputedPhot > upper_bound
# 删除极端值
light.cancer1025night.average <- light.cancer1025[!extreme_values, ]
plot_hr_model <- function(fu_var, incidental_var, data, y_label) {
  nightlightAverage.imputedPhot.medianCutoff <- quantile(data$nightlightAverage.imputedPhot, 0.50)
  dd <- datadist(data)
  options(datadist = 'dd')
  dd$limits$nightlightAverage.imputedPhot[2] <- 0
  fit.agesex <- cph(Surv(data[[fu_var]], data[[incidental_var]]) ~ 
                      rcs(nightlightAverage.imputedPhot, 4) + age.acti + sex31, 
                    data = data)
  HR.agesex <- Predict(fit.agesex, nightlightAverage.imputedPhot, fun = exp, ref.zero = TRUE)
  fit.agesexOthers <- cph(Surv(data[[fu_var]], data[[incidental_var]]) ~ 
                            rcs(nightlightAverage.imputedPhot, 4) + age.acti + sex31 + ethnic.white21000.2gp + 
                            townsend.deprivation.index189 + assessment.centre54 + Final_Education_FULL + 
                            Final_Smoking_status_FULL + Final_Alcohol_frequency_categories_FULL + Final_BMI_categories_FULL + 
                            photoperiod + MVPA1005M400.Weekly.0.23 + acc_sleep_eff_AD_mn, 
                          data = data)
  HR.agesexOthers <- Predict(fit.agesexOthers, nightlightAverage.imputedPhot, fun = exp, ref.zero = TRUE)
  p2 <- ggplot() + 
    geom_line(data = HR.agesex, aes(x = nightlightAverage.imputedPhot, y = yhat, color = "Model 1"), size = 1.2) +
    geom_line(data = HR.agesexOthers, aes(x = nightlightAverage.imputedPhot, y = yhat, color = "Model 2"), size = 1.2) +
    geom_ribbon(data = HR.agesex, aes(x = nightlightAverage.imputedPhot, ymin = lower, ymax = upper), alpha = 0.2, fill = "#D13") +
    geom_ribbon(data = HR.agesexOthers, aes(x = nightlightAverage.imputedPhot, ymin = lower, ymax = upper), alpha = 0.2, fill = "#08c2f5") +
    geom_hline(yintercept = 1, color = "black", size = 1) +
    geom_vline(xintercept = nightlightAverage.imputedPhot.medianCutoff, color = "red", linetype = "dashed", size = 1) +
    labs(x = "night light Average", y = y_label, color = "Model") +  # 动态设置 y 轴标签
    scale_x_continuous(
      limits = c(nightlightAverage.imputedPhot.medianCutoff, 300), 
      breaks = c(nightlightAverage.imputedPhot.medianCutoff, 200,300),
      labels = scales::label_number(accuracy = 1)  # 使用 label_number 控制数字格式，不带逗号
    ) + 
    scale_y_continuous(limits = c(0.5, 1.5), breaks = seq(0.5, 1.5, 0.5)) +
    scale_color_manual(values = c("Model 1" = "#D13", "Model 2" = "#08c2f5")) +
    theme_minimal(base_size = 16) +
    theme(
      legend.position = "top", 
      plot.title = element_text(hjust = 0.5, size = 18, face = "bold"),
      axis.title = element_text(size = 14),
      axis.text = element_text(size = 12),
      axis.line = element_line(size = 1, color = "black"),  # 显示X轴和Y轴
      axis.ticks.x = element_line(size = 1, color = "black"),  # X轴刻度
      axis.ticks.y = element_line(size = 1, color = "black"),  # Y轴刻度
      panel.grid.major = element_blank(),  # 禁用主网格线
      panel.grid.minor = element_blank()  # 禁用次网格线
    )
  return(p2)
}
variable_combinations <- list(
  list(fu_var = "FUduration.acti.Pancreas.Mortality.ICD10", incidental_var = "Incidental.acti.Pancreas.Mortality.ICD10", y_label = "HR for Pancreas Cancer"),
  list(fu_var = "FUduration.acti.Oralcavity.Mortality.ICD10", incidental_var = "Incidental.acti.Oralcavity.Mortality.ICD10", y_label = "HR for Oralcavity Cancer"),
  list(fu_var = "FUduration.acti.Endometrium.Mortality.ICD10", incidental_var = "Incidental.acti.Endometrium.Mortality.ICD10", y_label = "HR for Endometrium Cancer"),
  list(fu_var = "FUduration.acti.Smallintestine.Mortality.ICD10", incidental_var = "Incidental.acti.Smallintestine.Mortality.ICD10", y_label = "HR for Smallintestine Cancer")) 
plot_list <- lapply(variable_combinations, function(vars) {
  plot_hr_model(vars$fu_var, vars$incidental_var, light.cancer1025night.average, vars$y_label)
})
combined_plot <- grid.arrange(grobs = plot_list, ncol = 4,nrow =2)
ggsave("night light-cancer mortality-average4.pdf", combined_plot, width = 20, height = 10, dpi = 600)
colnames(light.cancer1025day.averageday.average)

# different covariates 
frq(light.cancer1025$beforesleep3hlightPeriod.imputedPhot)
light.cancer1025 <- light.cancer1025[!is.na(light.cancer1025$beforesleep3hlightPeriod.imputedPhot), ]
#1.Day light and cancer incidence 
lower_bound <- Q1 - 1.5 * IQR_value
upper_bound <- Q3 + 1.5 * IQR_value
extreme_values <- light.cancer1025$beforesleep3hlightPeriod.imputedPhot < lower_bound | light.cancer1025$beforesleep3hlightPeriod.imputedPhot > upper_bound
light.cancer1025day.average <- light.cancer1025[!extreme_values, ]
plot_hr_model <- function(fu_var, incidental_var, data, y_label) {
  beforesleep3hlightPeriod.imputedPhot.medianCutoff <- quantile(data$beforesleep3hlightPeriod.imputedPhot, 0.50)
  dd <- datadist(data)
  options(datadist = 'dd')
  dd$limits$beforesleep3hlightPeriod.imputedPhot[2] <- 0
  fit.agesex <- cph(Surv(data[[fu_var]], data[[incidental_var]]) ~ 
                      rcs(beforesleep3hlightPeriod.imputedPhot, 4) + age.acti + sex31, 
                    data = data)
  HR.agesex <- Predict(fit.agesex, beforesleep3hlightPeriod.imputedPhot, fun = exp, ref.zero = TRUE)
  fit.agesexOthers <- cph(Surv(data[[fu_var]], data[[incidental_var]]) ~ 
                            rcs(beforesleep3hlightPeriod.imputedPhot, 4) + age.acti + sex31 + ethnic.white21000.2gp + 
                            townsend.deprivation.index189 + assessment.centre54 + Final_Education_FULL + 
                            Final_Healthy_diet_score_FULL + Final_Smoking_status_FULL + 
                            Final_Alcohol_frequency_categories_FULL + Final_BMI_categories_FULL + 
                            photoperiod + MVPA1005M400.Weekly.0.23 + acc_sleep_dur_AD_mn.3gp, 
                          data = data)
  HR.agesexOthers <- Predict(fit.agesexOthers, beforesleep3hlightPeriod.imputedPhot, fun = exp, ref.zero = TRUE)
  p1 <- ggplot() + 
    geom_line(data = HR.agesex, aes(x = beforesleep3hlightPeriod.imputedPhot, y = yhat, color = "Model 1"), size = 1.2) +
    geom_line(data = HR.agesexOthers, aes(x = beforesleep3hlightPeriod.imputedPhot, y = yhat, color = "Model 2"), size = 1.2) +
    geom_ribbon(data = HR.agesex, aes(x = beforesleep3hlightPeriod.imputedPhot, ymin = lower, ymax = upper), alpha = 0.2, fill = "#D13") +
    geom_ribbon(data = HR.agesexOthers, aes(x = beforesleep3hlightPeriod.imputedPhot, ymin = lower, ymax = upper), alpha = 0.2, fill = "#08c2f5") +
    geom_hline(yintercept = 1, color = "black", size = 1) +
    geom_vline(xintercept = beforesleep3hlightPeriod.imputedPhot.medianCutoff, color = "red", linetype = "dashed", size = 1) +
    labs(x = "Day light Average", y = y_label, color = "Model") +  # 动态设置 y 轴标签
    scale_x_continuous(
      limits = c(beforesleep3hlightPeriod.imputedPhot.medianCutoff, 3.5), 
      breaks = c(beforesleep3hlightPeriod.imputedPhot.medianCutoff, 2,2.5,3,3.5),
      labels = scales::label_number(accuracy = 1)  # 使用 label_number 控制数字格式，不带逗号
    ) + 
    scale_y_continuous(limits = c(0.5, 1.5), breaks = seq(0.5, 1.5, 0.5)) +
    scale_color_manual(values = c("Model 1" = "#D13", "Model 2" = "#08c2f5")) +
    theme_minimal(base_size = 16) +
    theme(
      legend.position = "top", 
      plot.title = element_text(hjust = 0.5, size = 18, face = "bold"),
      axis.title = element_text(size = 14),
      axis.text = element_text(size = 12),
      axis.line = element_line(size = 1, color = "black"),  # 显示X轴和Y轴
      axis.ticks.x = element_line(size = 1, color = "black"),  # X轴刻度
      axis.ticks.y = element_line(size = 1, color = "black"),  # Y轴刻度
      panel.grid.major = element_blank(),  # 禁用主网格线
      panel.grid.minor = element_blank()  # 禁用次网格线
    )
  return(p1)
}
variable_combinations <- list(
  list(fu_var = "FUduration.acti.Cancers.HDC.ICD10", incidental_var = "Incidental.acti.Cancers.HDC.ICD10", y_label = "HR for Cancers"),
  list(fu_var = "FUduration.acti.ColorectalCancer.HDC.ICD10", incidental_var = "Incidental.acti.ColorectalCancer.HDC.ICD10", y_label = "HR for Colorectal Cancer"),
  list(fu_var = "FUduration.acti.Gastrointestinal.HDC.ICD10", incidental_var = "Incidental.acti.Gastrointestinal.HDC.ICD10", y_label = "HR for Gastrointestinal"),
  list(fu_var = "FUduration.acti.LungCancer.HDC.ICD10", incidental_var = "Incidental.acti.LungCancer.HDC.ICD10", y_label = "HR for Lung Cancer"),
  list(fu_var = "FUduration.acti.Colon.HDC.ICD10", incidental_var = "Incidental.acti.Colon.HDC.ICD10", y_label = "HR for Colon Cancer"),
  list(fu_var = "FUduration.acti.Lymphatictissue.HDC.ICD10", incidental_var = "Incidental.acti.Lymphatictissue.HDC.ICD10", y_label = "HR for Lymphatictissue Cancer"),
  list(fu_var = "FUduration.acti.BreastCancer.HDC.ICD10", incidental_var = "Incidental.acti.BreastCancer.HDC.ICD10", y_label = "HR for Breast Cancer"),
  list(fu_var = "FUduration.acti.Oesophagus.HDC.ICD10", incidental_var = "Incidental.acti.Oesophagus.HDC.ICD10", y_label = "HR for Oesophagus Cancer"))
plot_list <- lapply(variable_combinations, function(vars) {
  plot_hr_model(vars$fu_var, vars$incidental_var, light.cancer1025day.average, vars$y_label)
})
combined_plot <- grid.arrange(grobs = plot_list, ncol = 4, nrow = 4)
ggsave("cancer.incidence-before3h.pdf", combined_plot, width = 20, height = 20, dpi = 600)

#Night light and Cancer incidence
lower_bound <- Q1 - 1.5 * IQR_value
upper_bound <- Q3 + 1.5 * IQR_value
# 找出极端值
extreme_values <- light.cancer1025$nightlightAverage.imputedPhot < lower_bound | light.cancer1025$nightlightAverage.imputedPhot > upper_bound
# 删除极端值
light.cancer1025night.average <- light.cancer1025[!extreme_values, ]
plot_hr_model <- function(fu_var, incidental_var, data, y_label) {
  nightlightAverage.imputedPhot.medianCutoff <- quantile(data$nightlightAverage.imputedPhot, 0.50)
  dd <- datadist(data)
  options(datadist = 'dd')
  dd$limits$nightlightAverage.imputedPhot[2] <- 0
  fit.agesex <- cph(Surv(data[[fu_var]], data[[incidental_var]]) ~ 
                      rcs(nightlightAverage.imputedPhot, 4) + age.acti + sex31, 
                    data = data)
  HR.agesex <- Predict(fit.agesex, nightlightAverage.imputedPhot, fun = exp, ref.zero = TRUE)
  fit.agesexOthers <- cph(Surv(data[[fu_var]], data[[incidental_var]]) ~ 
                            rcs(nightlightAverage.imputedPhot, 4) + age.acti + sex31 + ethnic.white21000.2gp + 
                            townsend.deprivation.index189 + assessment.centre54 + Final_Education_FULL + 
                            Final_Smoking_status_FULL + Final_Alcohol_frequency_categories_FULL + Final_BMI_categories_FULL + 
                            photoperiod + MVPA1005M400.Weekly.0.23 + acc_sleep_dur_AD_mn.3gp, 
                          data = data)
  HR.agesexOthers <- Predict(fit.agesexOthers, nightlightAverage.imputedPhot, fun = exp, ref.zero = TRUE)
  p2 <- ggplot() + 
    geom_line(data = HR.agesex, aes(x = nightlightAverage.imputedPhot, y = yhat, color = "Model 1"), size = 1.2) +
    geom_line(data = HR.agesexOthers, aes(x = nightlightAverage.imputedPhot, y = yhat, color = "Model 2"), size = 1.2) +
    geom_ribbon(data = HR.agesex, aes(x = nightlightAverage.imputedPhot, ymin = lower, ymax = upper), alpha = 0.2, fill = "#D13") +
    geom_ribbon(data = HR.agesexOthers, aes(x = nightlightAverage.imputedPhot, ymin = lower, ymax = upper), alpha = 0.2, fill = "#08c2f5") +
    geom_hline(yintercept = 1, color = "black", size = 1) +
    geom_vline(xintercept = nightlightAverage.imputedPhot.medianCutoff, color = "red", linetype = "dashed", size = 1) +
    labs(x = "night light Average", y = y_label, color = "Model") +  # 动态设置 y 轴标签
    scale_x_continuous(
      limits = c(nightlightAverage.imputedPhot.medianCutoff, 300), 
      breaks = c(nightlightAverage.imputedPhot.medianCutoff, 200,300),
      labels = scales::label_number(accuracy = 1)  # 使用 label_number 控制数字格式，不带逗号
    ) + 
    scale_y_continuous(limits = c(0.5, 1.5), breaks = seq(0.5, 1.5, 0.5)) +
    scale_color_manual(values = c("Model 1" = "#D13", "Model 2" = "#08c2f5")) +
    theme_minimal(base_size = 16) +
    theme(
      legend.position = "top", 
      plot.title = element_text(hjust = 0.5, size = 18, face = "bold"),
      axis.title = element_text(size = 14),
      axis.text = element_text(size = 12),
      axis.line = element_line(size = 1, color = "black"),  # 显示X轴和Y轴
      axis.ticks.x = element_line(size = 1, color = "black"),  # X轴刻度
      axis.ticks.y = element_line(size = 1, color = "black"),  # Y轴刻度
      panel.grid.major = element_blank(),  # 禁用主网格线
      panel.grid.minor = element_blank()  # 禁用次网格线
    )
  return(p2)
}
variable_combinations <- list(
  list(fu_var = "FUduration.acti.Pancreas.Mortality.ICD10", incidental_var = "Incidental.acti.Pancreas.Mortality.ICD10", y_label = "HR for Pancreas Cancer"),
  list(fu_var = "FUduration.acti.Oralcavity.Mortality.ICD10", incidental_var = "Incidental.acti.Oralcavity.Mortality.ICD10", y_label = "HR for Oralcavity Cancer"),
  list(fu_var = "FUduration.acti.Endometrium.Mortality.ICD10", incidental_var = "Incidental.acti.Endometrium.Mortality.ICD10", y_label = "HR for Endometrium Cancer"),
  list(fu_var = "FUduration.acti.Smallintestine.Mortality.ICD10", incidental_var = "Incidental.acti.Smallintestine.Mortality.ICD10", y_label = "HR for Smallintestine Cancer")) 
plot_list <- lapply(variable_combinations, function(vars) {
  plot_hr_model(vars$fu_var, vars$incidental_var, light.cancer1025night.average, vars$y_label)
})
combined_plot <- grid.arrange(grobs = plot_list, ncol = 4,nrow =2)
ggsave("night light-cancer mortality-average4.pdf", combined_plot, width = 20, height = 10, dpi = 600)

#change variable types
light.cancer1025$daylightAverage.imputedPhot.4gp <- as.factor(light.cancer1025$daylightAverage.imputedPhot.4gp)
light.cancer1025$nightlightAverage.imputedPhot.4gp <- as.factor(light.cancer1025$nightlightAverage.imputedPhot.4gp)
light.cancer1025$age.acti <- as.numeric(light.cancer1025$age.acti)
light.cancer1025$sex31 <- as.numeric(light.cancer1025$sex31)
light.cancer1025$ethnic.white21000.2gp <- as.numeric(light.cancer1025$ethnic.white21000.2gp)
light.cancer1025$assessment.centre54 <- factor(light.cancer1025$assessment.centre54)
light.cancer1025$Final_Education_FULL <- as.numeric(light.cancer1025$Final_Education_FULL)
light.cancer1025$Depression.comorbidities.FINAL <- as.numeric(light.cancer1025$Depression.comorbidities.FINAL)
light.cancer1025$CVDs.comorbidities.Baseline <- as.numeric(light.cancer1025$CVDs.comorbidities.Baseline)
light.cancer1025$Hypertension.comorbidities.FINAL <- as.numeric(light.cancer1025$Hypertension.comorbidities.FINAL)
light.cancer1025$Diabetes.comorbidities.FINAL <- as.numeric(light.cancer1025$Diabetes.comorbidities.FINAL)
light.cancer1025$start.time.of.wear90010.season <- factor(light.cancer1025$start.time.of.wear90010.season)
light.cancer1025$Final_Healthy_diet_score_FULL <- as.numeric(light.cancer1025$Final_Healthy_diet_score_FULL)
light.cancer1025$Final_Smoking_status_FULL <- as.numeric(light.cancer1025$Final_Smoking_status_FULL)
light.cancer1025$Final_Alcohol_frequency_categories_FULL <- as.numeric(light.cancer1025$Final_Alcohol_frequency_categories_FULL)
light.cancer1025$Final_BMI_categories_FULL <- as.numeric(light.cancer1025$Final_BMI_categories_FULL)
light.cancer1025$MVPA1005M400.Weekly.0.23 <- as.numeric(light.cancer1025$MVPA1005M400.Weekly.0.23)
light.cancer1025$photoperiod <- as.numeric(light.cancer1025$photoperiod)
light.cancer1025$acc_sleep_eff_AD_mn <- as.numeric(light.cancer1025$acc_sleep_eff_AD_mn)
quantile_value <- quantile(light.cancer1025$daylightAverage.imputedPhot, 0.80)
light.cancer1025$daylightAverage.imputedPhot.2gp <- ifelse(light.cancer1025$daylightAverage.imputedPhot <= quantile_value, "1", "2")
table(light.cancer1025$daylightAverage.imputedPhot.2gp)
quantile_value <- quantile(light.cancer1025$nightlightAverage.imputedPhot, 0.80)
light.cancer1025$nightlightAverage.imputedPhot.2gp <- ifelse(light.cancer1025$nightlightAverage.imputedPhot <= quantile_value, "1", "2")
table(light.cancer1025$nightlightAverage.imputedPhot.2gp)
#4 quantiles
quantiles <- quantile(light.cancer1025$daylightAverage.imputedPhot, probs = seq(0, 1, 0.25), na.rm = TRUE)
light.cancer1025$daylightAverage.imputedPhot.4gp <- cut(light.cancer1025$daylightAverage.imputedPhot,breaks = quantiles,labels = c("1", "2", "3", "4"), include.lowest = TRUE)
table(light.cancer1025$daylightAverage.imputedPhot.4gp)
quantiles <- quantile(light.cancer1025$nightlightAverage.imputedPhot, probs = seq(0, 1, 0.25), na.rm = TRUE)
light.cancer1025$nightlightAverage.imputedPhot.4gp <- cut(light.cancer1025$nightlightAverage.imputedPhot,breaks = quantiles,labels = c("1", "2", "3", "4"), include.lowest = TRUE)
table(light.cancer1025$nightlightAverage.imputedPhot.4gp)


#Cox regression 
#model 1:age.acti+sex31
#model 2:age.acti+sex31+ethnic.white21000.2gp+townsend.deprivation.index189+assessment.centre54+Final_Education_FULL+Final_BMI_categories_FULL+Final_Healthy_diet_score_FULL+Final_Smoking_status_FULL+Final_Alcohol_frequency_categories_FULL
#model 3:age.acti+sex31+ethnic.white21000.2gp+townsend.deprivation.index189+assessment.centre54+Final_Education_FULL+Final_BMI_categories_FULL+Final_Healthy_diet_score_FULL+Final_Smoking_status_FULL+Final_Alcohol_frequency_categories_FULL+photoperiod+acc_sleep_eff_AD_mn
library(writexl)
quantile_value <- quantile(light.cancer1216$daylightAverage.imputedPhot, 0.80)
light.cancer1216$daylightAverage.imputedPhot.2gp <- ifelse(light.cancer1216$daylightAverage.imputedPhot <= quantile_value, "1", "2")
table(light.cancer1216$daylightAverage.imputedPhot.2gp)
quantile_value <- quantile(light.cancer1216$nightlightAverage.imputedPhot, 0.80)
light.cancer1216$nightlightAverage.imputedPhot.2gp <- ifelse(light.cancer1216$nightlightAverage.imputedPhot <= quantile_value, "1", "2")
table(light.cancer1216$nightlightAverage.imputedPhot.2gp)
#2gp-daylightAverage.imputedPhot
results <- data.frame(Model = character(0), Nevent = integer(0), N = integer(0), ExpCoef1 = character(0))
# Model 1
cox.daylightAverage.imputedPhot.FullAdjusted <- coxph(Surv(FUduration.acti.Gastrointestinal.HDC.ICD10, Incidental.acti.Gastrointestinal.HDC.ICD10) ~ daylightAverage.imputedPhot.2gp+age.acti+sex31, data = light.cancer1216)
model1_summary <- summary(cox.daylightAverage.imputedPhot.FullAdjusted)
ExpCoef1_with_CI <- paste0(round(exp(model1_summary$coefficients[1, 1]), 3), " (", round(model1_summary$conf.int[1, 3], 3), " - ", round(model1_summary$conf.int[1, 4], 3), "), ", round(model1_summary$coefficients[1, 5], 3))
results <- rbind(results, data.frame(Model = "Model 1",Nevent = model1_summary$nevent,N = model1_summary$n,ExpCoef1 = ExpCoef1_with_CI))
rm(cox.daylightAverage.imputedPhot.FullAdjusted)
# Model 2
cox.daylightAverage.imputedPhot.FullAdjusted <- coxph(Surv(FUduration.acti.Gastrointestinal.HDC.ICD10, Incidental.acti.Gastrointestinal.HDC.ICD10) ~ daylightAverage.imputedPhot.2gp+age.acti+sex31+ethnic.white21000.2gp+townsend.deprivation.index189+assessment.centre54+Final_Education_FULL+Final_BMI_categories_FULL+Final_Healthy_diet_score_FULL+Final_Smoking_status_FULL+Final_Alcohol_frequency_categories_FULL, data = light.cancer1216)
model2_summary <- summary(cox.daylightAverage.imputedPhot.FullAdjusted)
ExpCoef1_with_CI <- paste0(round(exp(model2_summary$coefficients[1, 1]), 3), " (", round(model2_summary$conf.int[1, 3], 3), " - ", round(model2_summary$conf.int[1, 4], 3), "), ", round(model2_summary$coefficients[1, 5], 3))
results <- rbind(results, data.frame(Model = "Model 2",Nevent = model2_summary$nevent,N = model2_summary$n,ExpCoef1 = ExpCoef1_with_CI))
rm(cox.daylightAverage.imputedPhot.FullAdjusted)
# Model 3
cox.daylightAverage.imputedPhot.FullAdjusted <- coxph(Surv(FUduration.acti.Gastrointestinal.HDC.ICD10, Incidental.acti.Gastrointestinal.HDC.ICD10) ~ daylightAverage.imputedPhot.2gp+age.acti+sex31+ethnic.white21000.2gp+townsend.deprivation.index189+assessment.centre54+Final_Education_FULL+Final_BMI_categories_FULL+Final_Healthy_diet_score_FULL+Final_Smoking_status_FULL+Final_Alcohol_frequency_categories_FULL+acc_sleep_eff_AD_mn+Family.history.cancer+photoperiod, data = light.cancer1216)
model3_summary <- summary(cox.daylightAverage.imputedPhot.FullAdjusted)
ExpCoef1_with_CI <- paste0(round(exp(model3_summary$coefficients[1, 1]), 3), " (", round(model3_summary$conf.int[1, 3], 3), " - ", round(model3_summary$conf.int[1, 4], 3), "), ", round(model3_summary$coefficients[1, 5], 3))
results <- rbind(results, data.frame(Model = "Model 3",Nevent = model3_summary$nevent,N = model3_summary$n,ExpCoef1 = ExpCoef1_with_CI))
rm(cox.daylightAverage.imputedPhot.FullAdjusted)
write.csv(results, "daylightAverage-Gastrointestinal.HDC2gp.csv", row.names = FALSE)

#2gp--nightlightAverage.imputedPhot
results <- data.frame(Model = character(0), Nevent = integer(0), N = integer(0), ExpCoef1 = character(0))
# Model 1
cox.nightlightAverage.imputedPhot.FullAdjusted <- coxph(Surv(FUduration.acti.Gastrointestinal.HDC.ICD10, Incidental.acti.Gastrointestinal.HDC.ICD10) ~ nightlightAverage.imputedPhot.2gp+age.acti+sex31, data = light.cancer1216)
model1_summary <- summary(cox.nightlightAverage.imputedPhot.FullAdjusted)
ExpCoef1_with_CI <- paste0(round(exp(model1_summary$coefficients[1, 1]), 3), " (", round(model1_summary$conf.int[1, 3], 3), " - ", round(model1_summary$conf.int[1, 4], 3), "), ", round(model1_summary$coefficients[1, 5], 3))
results <- rbind(results, data.frame(Model = "Model 1",Nevent = model1_summary$nevent,N = model1_summary$n,ExpCoef1 = ExpCoef1_with_CI))
rm(cox.nightlightAverage.imputedPhot.FullAdjusted)
# Model 2
cox.nightlightAverage.imputedPhot.FullAdjusted <- coxph(Surv(FUduration.acti.Gastrointestinal.HDC.ICD10, Incidental.acti.Gastrointestinal.HDC.ICD10) ~ nightlightAverage.imputedPhot.2gp+age.acti+sex31+ethnic.white21000.2gp+townsend.deprivation.index189+assessment.centre54+Final_Education_FULL+Final_BMI_categories_FULL+Final_Healthy_diet_score_FULL+Final_Smoking_status_FULL+Final_Alcohol_frequency_categories_FULL, data = light.cancer1216)
model2_summary <- summary(cox.nightlightAverage.imputedPhot.FullAdjusted)
ExpCoef1_with_CI <- paste0(round(exp(model2_summary$coefficients[1, 1]), 3), " (", round(model2_summary$conf.int[1, 3], 3), " - ", round(model2_summary$conf.int[1, 4], 3), "), ", round(model2_summary$coefficients[1, 5], 3))
results <- rbind(results, data.frame(Model = "Model 2",Nevent = model2_summary$nevent,N = model2_summary$n,ExpCoef1 = ExpCoef1_with_CI))
rm(cox.nightlightAverage.imputedPhot.FullAdjusted)
# Model 3
cox.nightlightAverage.imputedPhot.FullAdjusted <- coxph(Surv(FUduration.acti.Gastrointestinal.HDC.ICD10, Incidental.acti.Gastrointestinal.HDC.ICD10) ~ nightlightAverage.imputedPhot.2gp+age.acti+sex31+ethnic.white21000.2gp+townsend.deprivation.index189+assessment.centre54+Final_Education_FULL+Final_BMI_categories_FULL+Final_Healthy_diet_score_FULL+Final_Smoking_status_FULL+Final_Alcohol_frequency_categories_FULL+acc_sleep_eff_AD_mn+Family.history.cancer+photoperiod, data = light.cancer1216)
model3_summary <- summary(cox.nightlightAverage.imputedPhot.FullAdjusted)
ExpCoef1_with_CI <- paste0(round(exp(model3_summary$coefficients[1, 1]), 3), " (", round(model3_summary$conf.int[1, 3], 3), " - ", round(model3_summary$conf.int[1, 4], 3), "), ", round(model3_summary$coefficients[1, 5], 3))
results <- rbind(results, data.frame(Model = "Model 3",Nevent = model3_summary$nevent,N = model3_summary$n,ExpCoef1 = ExpCoef1_with_CI))
rm(cox.nightlightAverage.imputedPhot.FullAdjusted)
write.csv(results, "nightlightAverage-Gastrointestinal.HDC2gp.csv", row.names = FALSE)


#4gp
results <- data.frame(Model = character(0),Nevent = integer(0),N = integer(0),ExpCoefWithCI = character(0),stringsAsFactors = FALSE)
cox.nightlightAverage.imputedPhot.FullAdjusted <- coxph(Surv(FUduration.acti.Cancers.HDC.ICD10, Incidental.acti.Cancers.HDC.ICD10) ~ nightlightAverage.imputedPhot.4gp+age.acti+sex31, data = light.cancer1025)
model1_summary <- summary(cox.nightlightAverage.imputedPhot.FullAdjusted)
for (i in 1:nrow(model1_summary$coefficients)) {var_name <- rownames(model1_summary$coefficients)[i]
if (grepl("nightlightAverage.imputedPhot.4gp", var_name)) {
  ExpCoef1 <- round(exp(model1_summary$coefficients[i, 1]), 3)
  Lower95 <- round(model1_summary$conf.int[i, 3], 3)
  Upper95 <- round(model1_summary$conf.int[i, 4], 3)
  PValue1 <- round(model1_summary$coefficients[i, 5], 3)
  ExpCoefWithCI <- paste0(ExpCoef1, " (", Lower95, " - ", Upper95, "), ", PValue1)
  results <- rbind(results, data.frame(Model = "Model 1",Nevent = model1_summary$nevent,N = model1_summary$n,ExpCoefWithCI = ExpCoefWithCI))}}
rm(cox.nightlightAverage.imputedPhot.FullAdjusted)
cox.nightlightAverage.imputedPhot.FullAdjusted <- coxph(Surv(FUduration.acti.Cancers.HDC.ICD10, Incidental.acti.Cancers.HDC.ICD10) ~ nightlightAverage.imputedPhot.4gp+age.acti+sex31+ethnic.white21000.2gp+townsend.deprivation.index189+assessment.centre54+Final_Education_FULL+Final_BMI_categories_FULL+Final_Healthy_diet_score_FULL+Final_Smoking_status_FULL+Final_Alcohol_frequency_categories_FULL, data = light.cancer1025)
model2_summary <- summary(cox.nightlightAverage.imputedPhot.FullAdjusted)
for (i in 1:nrow(model2_summary$coefficients)) {
  var_name <- rownames(model2_summary$coefficients)[i]
  if (grepl("nightlightAverage.imputedPhot.4gp", var_name)) {
    ExpCoef1 <- round(exp(model2_summary$coefficients[i, 1]), 3)
    Lower95 <- round(model2_summary$conf.int[i, 3], 3)
    Upper95 <- round(model2_summary$conf.int[i, 4], 3)
    PValue1 <- round(model2_summary$coefficients[i, 5], 3)
    ExpCoefWithCI <- paste0(ExpCoef1, " (", Lower95, " - ", Upper95, "), ", PValue1)
    results <- rbind(results, data.frame(Model = "Model 2",Nevent = model2_summary$nevent,N = model2_summary$n,ExpCoefWithCI = ExpCoefWithCI))}}
rm(cox.nightlightAverage.imputedPhot.FullAdjusted)
cox.nightlightAverage.imputedPhot.FullAdjusted <- coxph(Surv(FUduration.acti.Cancers.HDC.ICD10, Incidental.acti.Cancers.HDC.ICD10) ~ nightlightAverage.imputedPhot.4gp+age.acti+sex31+ethnic.white21000.2gp+townsend.deprivation.index189+assessment.centre54+Final_Education_FULL+Final_BMI_categories_FULL+Final_Healthy_diet_score_FULL+Final_Smoking_status_FULL+Final_Alcohol_frequency_categories_FULL+acc_sleep_eff_AD_mn+Family.history.cancer+photoperiod+MVPA1005M400.Weekly.0.23, data = light.cancer1025)
model3_summary <- summary(cox.nightlightAverage.imputedPhot.FullAdjusted)
for (i in 1:nrow(model3_summary$coefficients)) { var_name <- rownames(model3_summary$coefficients)[i]
if (grepl("nightlightAverage.imputedPhot.4gp", var_name)) {
  ExpCoef1 <- round(exp(model3_summary$coefficients[i, 1]), 3)
  Lower95 <- round(model3_summary$conf.int[i, 3], 3)
  Upper95 <- round(model3_summary$conf.int[i, 4], 3)
  PValue1 <- round(model3_summary$coefficients[i, 5], 3)
  ExpCoefWithCI <- paste0(ExpCoef1, " (", Lower95, " - ", Upper95, "), ", PValue1)
  results <- rbind(results, data.frame(Model = "Model 3",Nevent = model3_summary$nevent,N = model3_summary$n,ExpCoefWithCI = ExpCoefWithCI))}}
rm(cox.nightlightAverage.imputedPhot.FullAdjusted)
write.csv(results, "nightlightAverage_Cancers_Incidence_Results_Combined.csv", row.names = FALSE)
#Day Light 
results <- data.frame(Model = character(0),Nevent = integer(0),N = integer(0),ExpCoefWithCI = character(0),stringsAsFactors = FALSE)
cox.daylightAverage.imputedPhot.FullAdjusted <- coxph(Surv(FUduration.acti.Cancers.HDC.ICD10, Incidental.acti.Cancers.HDC.ICD10) ~ daylightAverage.imputedPhot.4gp+age.acti+sex31, data = light.cancer1025)
model1_summary <- summary(cox.daylightAverage.imputedPhot.FullAdjusted)
for (i in 1:nrow(model1_summary$coefficients)) {var_name <- rownames(model1_summary$coefficients)[i]
if (grepl("daylightAverage.imputedPhot.4gp", var_name)) {
  ExpCoef1 <- round(exp(model1_summary$coefficients[i, 1]), 3)
  Lower95 <- round(model1_summary$conf.int[i, 3], 3)
  Upper95 <- round(model1_summary$conf.int[i, 4], 3)
  PValue1 <- round(model1_summary$coefficients[i, 5], 3)
  ExpCoefWithCI <- paste0(ExpCoef1, " (", Lower95, " - ", Upper95, "), ", PValue1)
  results <- rbind(results, data.frame(Model = "Model 1",Nevent = model1_summary$nevent,N = model1_summary$n,ExpCoefWithCI = ExpCoefWithCI))}}
rm(cox.daylightAverage.imputedPhot.FullAdjusted)
cox.daylightAverage.imputedPhot.FullAdjusted <- coxph(Surv(FUduration.acti.Cancers.HDC.ICD10, Incidental.acti.Cancers.HDC.ICD10) ~ daylightAverage.imputedPhot.4gp+age.acti+sex31+ethnic.white21000.2gp+townsend.deprivation.index189+assessment.centre54+Final_Education_FULL+Final_BMI_categories_FULL+Final_Healthy_diet_score_FULL+Final_Smoking_status_FULL+Final_Alcohol_frequency_categories_FULL, data = light.cancer1025)
model2_summary <- summary(cox.daylightAverage.imputedPhot.FullAdjusted)
for (i in 1:nrow(model2_summary$coefficients)) {
  var_name <- rownames(model2_summary$coefficients)[i]
  if (grepl("daylightAverage.imputedPhot.4gp", var_name)) {
    ExpCoef1 <- round(exp(model2_summary$coefficients[i, 1]), 3)
    Lower95 <- round(model2_summary$conf.int[i, 3], 3)
    Upper95 <- round(model2_summary$conf.int[i, 4], 3)
    PValue1 <- round(model2_summary$coefficients[i, 5], 3)
    ExpCoefWithCI <- paste0(ExpCoef1, " (", Lower95, " - ", Upper95, "), ", PValue1)
    results <- rbind(results, data.frame(Model = "Model 2",Nevent = model2_summary$nevent,N = model2_summary$n,ExpCoefWithCI = ExpCoefWithCI))}}
rm(cox.daylightAverage.imputedPhot.FullAdjusted)
cox.daylightAverage.imputedPhot.FullAdjusted <- coxph(Surv(FUduration.acti.Cancers.HDC.ICD10, Incidental.acti.Cancers.HDC.ICD10) ~ daylightAverage.imputedPhot.4gp+age.acti+sex31+ethnic.white21000.2gp+townsend.deprivation.index189+assessment.centre54+Final_Education_FULL+Final_BMI_categories_FULL+Final_Healthy_diet_score_FULL+Final_Smoking_status_FULL+Final_Alcohol_frequency_categories_FULL+acc_sleep_eff_AD_mn+Family.history.cancer+photoperiod+MVPA1005M400.Weekly.0.23, data = light.cancer1025)
model3_summary <- summary(cox.daylightAverage.imputedPhot.FullAdjusted)
for (i in 1:nrow(model3_summary$coefficients)) { var_name <- rownames(model3_summary$coefficients)[i]
if (grepl("daylightAverage.imputedPhot.4gp", var_name)) {
  ExpCoef1 <- round(exp(model3_summary$coefficients[i, 1]), 3)
  Lower95 <- round(model3_summary$conf.int[i, 3], 3)
  Upper95 <- round(model3_summary$conf.int[i, 4], 3)
  PValue1 <- round(model3_summary$coefficients[i, 5], 3)
  ExpCoefWithCI <- paste0(ExpCoef1, " (", Lower95, " - ", Upper95, "), ", PValue1)
  results <- rbind(results, data.frame(Model = "Model 3",Nevent = model3_summary$nevent,N = model3_summary$n,ExpCoefWithCI = ExpCoefWithCI))}}
rm(cox.daylightAverage.imputedPhot.FullAdjusted)
write.csv(results, "daylightAverage_Cancers_Incidence_Results_Combined.csv", row.names = FALSE)

frq(light.cancer1025$SW_history)
light.cancer1216 <- light.cancer1025[light.cancer1025$SW_history == 0, ]
light.cancer1216 <- light.cancer1216[!is.na(light.cancer1216$daylightAverage.imputedPhot), ]
colnames(light.cancer1216)
#RCS curve
#1.Day light and cancer incidence 
lower_bound <- Q1 - 1.5 * IQR_value
upper_bound <- Q3 + 1.5 * IQR_value
extreme_values <- light.cancer1216$daylightAverage.imputedPhot < lower_bound | light.cancer1216$daylightAverage.imputedPhot > upper_bound
light.cancer1216day.average <- light.cancer1216[!extreme_values, ]
plot_hr_model <- function(fu_var, incidental_var, data, y_label) {
  daylightAverage.imputedPhot.medianCutoff <- quantile(data$daylightAverage.imputedPhot, 0.50)
  dd <- datadist(data)
  options(datadist = 'dd')
  dd$limits$daylightAverage.imputedPhot[2] <- daylightAverage.imputedPhot.medianCutoff
  fit.agesex <- cph(Surv(data[[fu_var]], data[[incidental_var]]) ~ 
                      rcs(daylightAverage.imputedPhot, 4) + age.acti + sex31, 
                    data = data)
  HR.agesex <- Predict(fit.agesex, daylightAverage.imputedPhot, fun = exp, ref.zero = TRUE)
  fit.agesexOthers <- cph(Surv(data[[fu_var]], data[[incidental_var]]) ~ 
                            rcs(daylightAverage.imputedPhot, 4) + age.acti + sex31 + ethnic.white21000.2gp + 
                            townsend.deprivation.index189 + assessment.centre54 + Final_Education_FULL + 
                            Final_Smoking_status_FULL + Final_Alcohol_frequency_categories_FULL + Final_BMI_categories_FULL,
                          data = data)
  HR.agesexOthers <- Predict(fit.agesexOthers, daylightAverage.imputedPhot, fun = exp, ref.zero = TRUE)
  p1 <- ggplot() + 
    geom_line(data = HR.agesex, aes(x = daylightAverage.imputedPhot, y = yhat, color = "Model 1"), size = 1.2) +
    geom_line(data = HR.agesexOthers, aes(x = daylightAverage.imputedPhot, y = yhat, color = "Model 2"), size = 1.2) +
    geom_ribbon(data = HR.agesex, aes(x = daylightAverage.imputedPhot, ymin = lower, ymax = upper), alpha = 0.2, fill = "#D13") +
    geom_ribbon(data = HR.agesexOthers, aes(x = daylightAverage.imputedPhot, ymin = lower, ymax = upper), alpha = 0.2, fill = "#08c2f5") +
    geom_hline(yintercept = 1, color = "black", size = 1) +
    geom_vline(xintercept = daylightAverage.imputedPhot.medianCutoff, color = "red", linetype = "dashed", size = 1) +
    labs(x = "Day light Average", y = y_label, color = "Model") +  # 动态设置 y 轴标签
    scale_x_continuous(
      limits = c(0,4000), 
      breaks = c(0,1000,2000,3000,4000),
      labels = scales::label_number(accuracy = 1)  # 使用 label_number 控制数字格式，不带逗号
    ) + 
    scale_y_continuous(limits = c(0.5, 1.5), breaks = seq(0.5, 1.5, 0.5)) +
    scale_color_manual(values = c("Model 1" = "#D13", "Model 2" = "#08c2f5")) +
    theme_minimal(base_size = 16) +
    theme(
      legend.position = "top", 
      plot.title = element_text(hjust = 0.5, size = 18, face = "bold"),
      axis.title = element_text(size = 14),
      axis.text = element_text(size = 12),
      axis.line = element_line(size = 1, color = "black"),  # 显示X轴和Y轴
      axis.ticks.x = element_line(size = 1, color = "black"),  # X轴刻度
      axis.ticks.y = element_line(size = 1, color = "black"),  # Y轴刻度
      panel.grid.major = element_blank(),  # 禁用主网格线
      panel.grid.minor = element_blank()  # 禁用次网格线
    )
  return(p1)
}
variable_combinations <- list(
  list(fu_var = "FUduration.acti.Cancers.Mortality.ICD10", incidental_var = "Incidental.acti.Cancers.Mortality.ICD10", y_label = "HR for Cancers"),
  list(fu_var = "FUduration.acti.Gastrointestinal.Mortality.ICD10", incidental_var = "Incidental.acti.Gastrointestinal.Mortality.ICD10", y_label = "HR for Gastrointestinal")
)
plot_list <- lapply(variable_combinations, function(vars) {
  plot_hr_model(vars$fu_var, vars$incidental_var, light.cancer1216, vars$y_label)
})
combined_plot <- grid.arrange(grobs = plot_list, ncol = 2)
ggsave("SW.day.light.mortality1.pdf", combined_plot, width = 5, height = 3, dpi = 600)

#Night light----nightlightAverage.imputedPhot
lower_bound <- Q1 - 1.5 * IQR_value
upper_bound <- Q3 + 1.5 * IQR_value
extreme_values <- light.cancer1216$nightlightAverage.imputedPhot < lower_bound | light.cancer1216$nightlightAverage.imputedPhot > upper_bound
light.cancer1216night.average <- light.cancer1216[!extreme_values, ]

plot_hr_model <- function(fu_var, incidental_var, data, y_label) {
  nightlightAverage.imputedPhot.medianCutoff <- quantile(data$nightlightAverage.imputedPhot, 0.50)
  dd <- datadist(data)
  options(datadist = 'dd')
  dd$limits$nightlightAverage.imputedPhot[2] <- nightlightAverage.imputedPhot.medianCutoff
  fit.agesex <- cph(Surv(data[[fu_var]], data[[incidental_var]]) ~ 
                      rcs(nightlightAverage.imputedPhot, 4) + age.acti + sex31, 
                    data = data)
  HR.agesex <- Predict(fit.agesex, nightlightAverage.imputedPhot, fun = exp, ref.zero = TRUE)
  fit.agesexOthers <- cph(Surv(data[[fu_var]], data[[incidental_var]]) ~ 
                            rcs(nightlightAverage.imputedPhot, 4) + age.acti + sex31 + ethnic.white21000.2gp + 
                            townsend.deprivation.index189 + assessment.centre54 + Final_Education_FULL + 
                            Final_Smoking_status_FULL + Final_Alcohol_frequency_categories_FULL + Final_BMI_categories_FULL,
                          data = data)
  HR.agesexOthers <- Predict(fit.agesexOthers, nightlightAverage.imputedPhot, fun = exp, ref.zero = TRUE)
  p1 <- ggplot() + 
    geom_line(data = HR.agesex, aes(x = nightlightAverage.imputedPhot, y = yhat, color = "Model 1"), size = 1.2) +
    geom_line(data = HR.agesexOthers, aes(x = nightlightAverage.imputedPhot, y = yhat, color = "Model 2"), size = 1.2) +
    geom_ribbon(data = HR.agesex, aes(x = nightlightAverage.imputedPhot, ymin = lower, ymax = upper), alpha = 0.2, fill = "#D13") +
    geom_ribbon(data = HR.agesexOthers, aes(x = nightlightAverage.imputedPhot, ymin = lower, ymax = upper), alpha = 0.2, fill = "#08c2f5") +
    geom_hline(yintercept = 1, color = "black", size = 1) +
    geom_vline(xintercept = nightlightAverage.imputedPhot.medianCutoff, color = "red", linetype = "dashed", size = 1) +
    labs(x = "Night light Average", y = y_label, color = "Model") +  # 动态设置 y 轴标签
    scale_x_continuous(
      limits = c(0,2000), 
      breaks = c(0,500,1000,1500,2000),
      labels = scales::label_number(accuracy = 1)  # 使用 label_number 控制数字格式，不带逗号
    ) + 
    scale_y_continuous(limits = c(0.5, 1.5), breaks = seq(0.5, 1.5, 0.5)) +
    scale_color_manual(values = c("Model 1" = "#D13", "Model 2" = "#08c2f5")) +
    theme_minimal(base_size = 16) +
    theme(
      legend.position = "top", 
      plot.title = element_text(hjust = 0.5, size = 18, face = "bold"),
      axis.title = element_text(size = 14),
      axis.text = element_text(size = 12),
      axis.line = element_line(size = 1, color = "black"),  # 显示X轴和Y轴
      axis.ticks.x = element_line(size = 1, color = "black"),  # X轴刻度
      axis.ticks.y = element_line(size = 1, color = "black"),  # Y轴刻度
      panel.grid.major = element_blank(),  # 禁用主网格线
      panel.grid.minor = element_blank()  # 禁用次网格线
    )
  return(p1)
}
variable_combinations <- list(
  list(fu_var = "FUduration.acti.Cancers.Mortality.ICD10", incidental_var = "Incidental.acti.Cancers.Mortality.ICD10", y_label = "HR for Cancers"),
  list(fu_var = "FUduration.acti.Gastrointestinal.Mortality.ICD10", incidental_var = "Incidental.acti.Gastrointestinal.Mortality.ICD10", y_label = "HR for Gastrointestinal")
)
plot_list <- lapply(variable_combinations, function(vars) {
  plot_hr_model(vars$fu_var, vars$incidental_var, light.cancer1216, vars$y_label)
})
combined_plot <- grid.arrange(grobs = plot_list, ncol = 2)
ggsave("SW.night.light.mortality1.pdf", combined_plot, width = 5, height = 3, dpi = 600)
colnames(light.cancer1216)
#4gp
results <- data.frame(Model = character(0),Nevent = integer(0),N = integer(0),ExpCoefWithCI = character(0),stringsAsFactors = FALSE)
cox.nightlightAverage.imputedPhot.FullAdjusted <- coxph(Surv(FUduration.acti.ProstateCancer.Mortality.ICD10, Incidental.acti.ProstateCancer.Mortality.ICD10) ~ nightlightAverage.imputedPhot.4gp+age.acti+sex31, data = light.cancer1216)
model1_summary <- summary(cox.nightlightAverage.imputedPhot.FullAdjusted)
for (i in 1:nrow(model1_summary$coefficients)) {var_name <- rownames(model1_summary$coefficients)[i]
if (grepl("nightlightAverage.imputedPhot.4gp", var_name)) {
  ExpCoef1 <- round(exp(model1_summary$coefficients[i, 1]), 3)
  Lower95 <- round(model1_summary$conf.int[i, 3], 3)
  Upper95 <- round(model1_summary$conf.int[i, 4], 3)
  PValue1 <- round(model1_summary$coefficients[i, 5], 3)
  ExpCoefWithCI <- paste0(ExpCoef1, " (", Lower95, " - ", Upper95, "), ", PValue1)
  results <- rbind(results, data.frame(Model = "Model 1",Nevent = model1_summary$nevent,N = model1_summary$n,ExpCoefWithCI = ExpCoefWithCI))}}
rm(cox.nightlightAverage.imputedPhot.FullAdjusted)
cox.nightlightAverage.imputedPhot.FullAdjusted <- coxph(Surv(FUduration.acti.ProstateCancer.Mortality.ICD10, Incidental.acti.ProstateCancer.Mortality.ICD10) ~ nightlightAverage.imputedPhot.4gp+age.acti+sex31+ethnic.white21000.2gp+townsend.deprivation.index189+assessment.centre54+Final_Education_FULL+Final_BMI_categories_FULL+Final_Healthy_diet_score_FULL+Final_Smoking_status_FULL+Final_Alcohol_frequency_categories_FULL+acc_sleep_dur_AD_mn.3gp+Family.history.cancer+photoperiod+MVPA1005M400.Weekly.0.23, data = light.cancer1216)
model2_summary <- summary(cox.nightlightAverage.imputedPhot.FullAdjusted)
for (i in 1:nrow(model2_summary$coefficients)) {
  var_name <- rownames(model2_summary$coefficients)[i]
  if (grepl("nightlightAverage.imputedPhot.4gp", var_name)) {
    ExpCoef1 <- round(exp(model2_summary$coefficients[i, 1]), 3)
    Lower95 <- round(model2_summary$conf.int[i, 3], 3)
    Upper95 <- round(model2_summary$conf.int[i, 4], 3)
    PValue1 <- round(model2_summary$coefficients[i, 5], 3)
    ExpCoefWithCI <- paste0(ExpCoef1, " (", Lower95, " - ", Upper95, "), ", PValue1)
    results <- rbind(results, data.frame(Model = "Model 2",Nevent = model2_summary$nevent,N = model2_summary$n,ExpCoefWithCI = ExpCoefWithCI))}}
rm(cox.nightlightAverage.imputedPhot.FullAdjusted)
cox.nightlightAverage.imputedPhot.FullAdjusted <- coxph(Surv(FUduration.acti.ProstateCancer.Mortality.ICD10, Incidental.acti.ProstateCancer.Mortality.ICD10) ~ nightlightAverage.imputedPhot.4gp+age.acti+sex31+ethnic.white21000.2gp+townsend.deprivation.index189+assessment.centre54+Final_Education_FULL+Final_BMI_categories_FULL+Final_Healthy_diet_score_FULL+Final_Smoking_status_FULL+Final_Alcohol_frequency_categories_FULL+acc_sleep_dur_AD_mn.3gp+Family.history.cancer+photoperiod+MVPA1005M400.Weekly.0.23, data = light.cancer1216)
model3_summary <- summary(cox.nightlightAverage.imputedPhot.FullAdjusted)
for (i in 1:nrow(model3_summary$coefficients)) { var_name <- rownames(model3_summary$coefficients)[i]
if (grepl("nightlightAverage.imputedPhot.4gp", var_name)) {
  ExpCoef1 <- round(exp(model3_summary$coefficients[i, 1]), 3)
  Lower95 <- round(model3_summary$conf.int[i, 3], 3)
  Upper95 <- round(model3_summary$conf.int[i, 4], 3)
  PValue1 <- round(model3_summary$coefficients[i, 5], 3)
  ExpCoefWithCI <- paste0(ExpCoef1, " (", Lower95, " - ", Upper95, "), ", PValue1)
  results <- rbind(results, data.frame(Model = "Model 3",Nevent = model3_summary$nevent,N = model3_summary$n,ExpCoefWithCI = ExpCoefWithCI))}}
rm(cox.nightlightAverage.imputedPhot.FullAdjusted)
write.csv(results, "nightlight.ProstateCancer.Mortality.sw.csv", row.names = FALSE)
#Day Light 
results <- data.frame(Model = character(0),Nevent = integer(0),N = integer(0),ExpCoefWithCI = character(0),stringsAsFactors = FALSE)
cox.daylightAverage.imputedPhot.FullAdjusted <- coxph(Surv(FUduration.acti.ProstateCancer.Mortality.ICD10, Incidental.acti.ProstateCancer.Mortality.ICD10) ~ daylightAverage.imputedPhot.4gp+age.acti+sex31, data = light.cancer1216)
model1_summary <- summary(cox.daylightAverage.imputedPhot.FullAdjusted)
for (i in 1:nrow(model1_summary$coefficients)) {var_name <- rownames(model1_summary$coefficients)[i]
if (grepl("daylightAverage.imputedPhot.4gp", var_name)) {
  ExpCoef1 <- round(exp(model1_summary$coefficients[i, 1]), 3)
  Lower95 <- round(model1_summary$conf.int[i, 3], 3)
  Upper95 <- round(model1_summary$conf.int[i, 4], 3)
  PValue1 <- round(model1_summary$coefficients[i, 5], 3)
  ExpCoefWithCI <- paste0(ExpCoef1, " (", Lower95, " - ", Upper95, "), ", PValue1)
  results <- rbind(results, data.frame(Model = "Model 1",Nevent = model1_summary$nevent,N = model1_summary$n,ExpCoefWithCI = ExpCoefWithCI))}}
rm(cox.daylightAverage.imputedPhot.FullAdjusted)
cox.daylightAverage.imputedPhot.FullAdjusted <- coxph(Surv(FUduration.acti.ProstateCancer.Mortality.ICD10, Incidental.acti.ProstateCancer.Mortality.ICD10) ~ daylightAverage.imputedPhot.4gp+age.acti+sex31+ethnic.white21000.2gp+townsend.deprivation.index189+assessment.centre54+Final_Education_FULL+Final_BMI_categories_FULL+Final_Healthy_diet_score_FULL+Final_Smoking_status_FULL+Final_Alcohol_frequency_categories_FULL+acc_sleep_dur_AD_mn.3gp+Family.history.cancer+photoperiod+MVPA1005M400.Weekly.0.23, data = light.cancer1216)
model2_summary <- summary(cox.daylightAverage.imputedPhot.FullAdjusted)
for (i in 1:nrow(model2_summary$coefficients)) {
  var_name <- rownames(model2_summary$coefficients)[i]
  if (grepl("daylightAverage.imputedPhot.4gp", var_name)) {
    ExpCoef1 <- round(exp(model2_summary$coefficients[i, 1]), 3)
    Lower95 <- round(model2_summary$conf.int[i, 3], 3)
    Upper95 <- round(model2_summary$conf.int[i, 4], 3)
    PValue1 <- round(model2_summary$coefficients[i, 5], 3)
    ExpCoefWithCI <- paste0(ExpCoef1, " (", Lower95, " - ", Upper95, "), ", PValue1)
    results <- rbind(results, data.frame(Model = "Model 2",Nevent = model2_summary$nevent,N = model2_summary$n,ExpCoefWithCI = ExpCoefWithCI))}}
rm(cox.daylightAverage.imputedPhot.FullAdjusted)
cox.daylightAverage.imputedPhot.FullAdjusted <- coxph(Surv(FUduration.acti.ProstateCancer.Mortality.ICD10, Incidental.acti.ProstateCancer.Mortality.ICD10) ~ daylightAverage.imputedPhot.4gp+age.acti+sex31+ethnic.white21000.2gp+townsend.deprivation.index189+assessment.centre54+Final_Education_FULL+Final_BMI_categories_FULL+Final_Healthy_diet_score_FULL+Final_Smoking_status_FULL+Final_Alcohol_frequency_categories_FULL++acc_sleep_dur_AD_mn.3gp+Family.history.cancer+photoperiod+MVPA1005M400.Weekly.0.23, data = light.cancer1216)
model3_summary <- summary(cox.daylightAverage.imputedPhot.FullAdjusted)
for (i in 1:nrow(model3_summary$coefficients)) { var_name <- rownames(model3_summary$coefficients)[i]
if (grepl("daylightAverage.imputedPhot.4gp", var_name)) {
  ExpCoef1 <- round(exp(model3_summary$coefficients[i, 1]), 3)
  Lower95 <- round(model3_summary$conf.int[i, 3], 3)
  Upper95 <- round(model3_summary$conf.int[i, 4], 3)
  PValue1 <- round(model3_summary$coefficients[i, 5], 3)
  ExpCoefWithCI <- paste0(ExpCoef1, " (", Lower95, " - ", Upper95, "), ", PValue1)
  results <- rbind(results, data.frame(Model = "Model 3",Nevent = model3_summary$nevent,N = model3_summary$n,ExpCoefWithCI = ExpCoefWithCI))}}
rm(cox.daylightAverage.imputedPhot.FullAdjusted)
write.csv(results, "daylight.ProstateCancer.Mortality.sw.csv", row.names = FALSE)


frq(light.cancer1216$Incidental.acti.Cancers.HDC.ICD10)


light.cancer.mortality1219 <- light.cancer1216[light.cancer1216$Incidental.acti.Cancers.HDC.ICD10 == 1 | 
                                                 is.na(light.cancer1216$Incidental.acti.Cancers.HDC.ICD10), ]
#RCS curve
#1.Day light and cancer incidence 
plot_hr_model <- function(fu_var, incidental_var, data, y_label) {
  daylightAverage.imputedPhot.medianCutoff <- quantile(data$daylightAverage.imputedPhot, 0.50)
  dd <- datadist(data)
  options(datadist = 'dd')
  dd$limits$daylightAverage.imputedPhot[2] <- daylightAverage.imputedPhot.medianCutoff
  fit.agesex <- cph(Surv(data[[fu_var]], data[[incidental_var]]) ~ 
                      rcs(daylightAverage.imputedPhot, 4) + age.acti + sex31, 
                    data = data)
  HR.agesex <- Predict(fit.agesex, daylightAverage.imputedPhot, fun = exp, ref.zero = TRUE)
  fit.agesexOthers <- cph(Surv(data[[fu_var]], data[[incidental_var]]) ~ 
                            rcs(daylightAverage.imputedPhot, 4) + age.acti + sex31 + ethnic.white21000.2gp + 
                            townsend.deprivation.index189 + assessment.centre54 + Final_Education_FULL + 
                            Final_Smoking_status_FULL + Final_Alcohol_frequency_categories_FULL + Final_BMI_categories_FULL,
                          data = data)
  HR.agesexOthers <- Predict(fit.agesexOthers, daylightAverage.imputedPhot, fun = exp, ref.zero = TRUE)
  p1 <- ggplot() + 
    geom_line(data = HR.agesex, aes(x = daylightAverage.imputedPhot, y = yhat, color = "Model 1"), size = 1.2) +
    geom_line(data = HR.agesexOthers, aes(x = daylightAverage.imputedPhot, y = yhat, color = "Model 2"), size = 1.2) +
    geom_ribbon(data = HR.agesex, aes(x = daylightAverage.imputedPhot, ymin = lower, ymax = upper), alpha = 0.2, fill = "#D13") +
    geom_ribbon(data = HR.agesexOthers, aes(x = daylightAverage.imputedPhot, ymin = lower, ymax = upper), alpha = 0.2, fill = "#08c2f5") +
    geom_hline(yintercept = 1, color = "black", size = 1) +
    geom_vline(xintercept = daylightAverage.imputedPhot.medianCutoff, color = "red", linetype = "dashed", size = 1) +
    labs(x = "Day light Average", y = y_label, color = "Model") +  # 动态设置 y 轴标签
    scale_x_continuous(
      limits = c(0,4000), 
      breaks = c(0,1000,2000,3000,4000),
      labels = scales::label_number(accuracy = 1)  # 使用 label_number 控制数字格式，不带逗号
    ) + 
    scale_y_continuous(limits = c(0.5, 1.5), breaks = seq(0.5, 1.5, 0.5)) +
    scale_color_manual(values = c("Model 1" = "#D13", "Model 2" = "#08c2f5")) +
    theme_minimal(base_size = 16) +
    theme(
      legend.position = "top", 
      plot.title = element_text(hjust = 0.5, size = 18, face = "bold"),
      axis.title = element_text(size = 14),
      axis.text = element_text(size = 12),
      axis.line = element_line(size = 1, color = "black"),  # 显示X轴和Y轴
      axis.ticks.x = element_line(size = 1, color = "black"),  # X轴刻度
      axis.ticks.y = element_line(size = 1, color = "black"),  # Y轴刻度
      panel.grid.major = element_blank(),  # 禁用主网格线
      panel.grid.minor = element_blank()  # 禁用次网格线
    )
  return(p1)
}
variable_combinations <- list(
  list(fu_var = "FUduration.acti.Cancers.Mortality.ICD10", incidental_var = "Incidental.acti.Cancers.Mortality.ICD10", y_label = "HR for Cancers"),
  list(fu_var = "FUduration.acti.Gastrointestinal.Mortality.ICD10", incidental_var = "Incidental.acti.Gastrointestinal.Mortality.ICD10", y_label = "HR for Gastrointestinal"),
  list(fu_var = "FUduration.acti.BreastCancer.Mortality.ICD10", incidental_var = "Incidental.acti.BreastCancer.Mortality.ICD10", y_label = "HR for BreastCancer"),
  list(fu_var = "FUduration.acti.LungCancer.Mortality.ICD10", incidental_var = "Incidental.acti.LungCancer.Mortality.ICD10", y_label = "HR for LungCancer"),
  list(fu_var = "FUduration.acti.ProstateCancer.Mortality.ICD10", incidental_var = "Incidental.acti.ProstateCancer.Mortality.ICD10", y_label = "HR for ProstateCancer")
)
plot_list <- lapply(variable_combinations, function(vars) {
  plot_hr_model(vars$fu_var, vars$incidental_var, light.cancer.mortality1219, vars$y_label)
})
combined_plot <- grid.arrange(grobs = plot_list, ncol = 3, nrow = 2)
ggsave("SW.day.light.mortality.cancer.baseline.pdf", combined_plot, width = 5, height = 8, dpi = 600)

#Night light----nightlightAverage.imputedPhot
plot_hr_model <- function(fu_var, incidental_var, data, y_label) {
  nightlightAverage.imputedPhot.medianCutoff <- quantile(data$nightlightAverage.imputedPhot, 0.50)
  dd <- datadist(data)
  options(datadist = 'dd')
  dd$limits$nightlightAverage.imputedPhot[2] <- nightlightAverage.imputedPhot.medianCutoff
  fit.agesex <- cph(Surv(data[[fu_var]], data[[incidental_var]]) ~ 
                      rcs(nightlightAverage.imputedPhot, 4) + age.acti + sex31, 
                    data = data)
  HR.agesex <- Predict(fit.agesex, nightlightAverage.imputedPhot, fun = exp, ref.zero = TRUE)
  fit.agesexOthers <- cph(Surv(data[[fu_var]], data[[incidental_var]]) ~ 
                            rcs(nightlightAverage.imputedPhot, 4) + age.acti + sex31 + ethnic.white21000.2gp + 
                            townsend.deprivation.index189 + assessment.centre54 + Final_Education_FULL + 
                            Final_Smoking_status_FULL + Final_Alcohol_frequency_categories_FULL + Final_BMI_categories_FULL,
                          data = data)
  HR.agesexOthers <- Predict(fit.agesexOthers, nightlightAverage.imputedPhot, fun = exp, ref.zero = TRUE)
  p1 <- ggplot() + 
    geom_line(data = HR.agesex, aes(x = nightlightAverage.imputedPhot, y = yhat, color = "Model 1"), size = 1.2) +
    geom_line(data = HR.agesexOthers, aes(x = nightlightAverage.imputedPhot, y = yhat, color = "Model 2"), size = 1.2) +
    geom_ribbon(data = HR.agesex, aes(x = nightlightAverage.imputedPhot, ymin = lower, ymax = upper), alpha = 0.2, fill = "#D13") +
    geom_ribbon(data = HR.agesexOthers, aes(x = nightlightAverage.imputedPhot, ymin = lower, ymax = upper), alpha = 0.2, fill = "#08c2f5") +
    geom_hline(yintercept = 1, color = "black", size = 1) +
    geom_vline(xintercept = nightlightAverage.imputedPhot.medianCutoff, color = "red", linetype = "dashed", size = 1) +
    labs(x = "Night light Average", y = y_label, color = "Model") +  # 动态设置 y 轴标签
    scale_x_continuous(
      limits = c(0,2000), 
      breaks = c(0,500,1000,1500,2000),
      labels = scales::label_number(accuracy = 1)  # 使用 label_number 控制数字格式，不带逗号
    ) + 
    scale_y_continuous(limits = c(0.5, 1.5), breaks = seq(0.5, 1.5, 0.5)) +
    scale_color_manual(values = c("Model 1" = "#D13", "Model 2" = "#08c2f5")) +
    theme_minimal(base_size = 16) +
    theme(
      legend.position = "top", 
      plot.title = element_text(hjust = 0.5, size = 18, face = "bold"),
      axis.title = element_text(size = 14),
      axis.text = element_text(size = 12),
      axis.line = element_line(size = 1, color = "black"),  # 显示X轴和Y轴
      axis.ticks.x = element_line(size = 1, color = "black"),  # X轴刻度
      axis.ticks.y = element_line(size = 1, color = "black"),  # Y轴刻度
      panel.grid.major = element_blank(),  # 禁用主网格线
      panel.grid.minor = element_blank()  # 禁用次网格线
    )
  return(p1)
}
variable_combinations <- list(
  list(fu_var = "FUduration.acti.Cancers.Mortality.ICD10", incidental_var = "Incidental.acti.Cancers.Mortality.ICD10", y_label = "HR for Cancers"),
  list(fu_var = "FUduration.acti.Gastrointestinal.Mortality.ICD10", incidental_var = "Incidental.acti.Gastrointestinal.Mortality.ICD10", y_label = "HR for Gastrointestinal"),
  list(fu_var = "FUduration.acti.BreastCancer.Mortality.ICD10", incidental_var = "Incidental.acti.BreastCancer.Mortality.ICD10", y_label = "HR for BreastCancer"),
  list(fu_var = "FUduration.acti.LungCancer.Mortality.ICD10", incidental_var = "Incidental.acti.LungCancer.Mortality.ICD10", y_label = "HR for LungCancer"),
  list(fu_var = "FUduration.acti.ProstateCancer.Mortality.ICD10", incidental_var = "Incidental.acti.ProstateCancer.Mortality.ICD10", y_label = "HR for ProstateCancer")
)
plot_list <- lapply(variable_combinations, function(vars) {
  plot_hr_model(vars$fu_var, vars$incidental_var, light.cancer.mortality1219, vars$y_label)
})
combined_plot <- grid.arrange(grobs = plot_list, ncol = 3, nrow = 2)
ggsave("SW.night.light.mortality.cancer.baseline.pdf", combined_plot, width = 5, height = 8, dpi = 600)

#4gp
results <- data.frame(Model = character(0),Nevent = integer(0),N = integer(0),ExpCoefWithCI = character(0),stringsAsFactors = FALSE)
cox.nightlightAverage.imputedPhot.FullAdjusted <- coxph(Surv(FUduration.acti.BreastCancer.Mortality.ICD10, Incidental.acti.BreastCancer.Mortality.ICD10) ~ nightlightAverage.imputedPhot.4gp+age.acti+sex31, data = light.cancer.mortality1219)
model1_summary <- summary(cox.nightlightAverage.imputedPhot.FullAdjusted)
for (i in 1:nrow(model1_summary$coefficients)) {var_name <- rownames(model1_summary$coefficients)[i]
if (grepl("nightlightAverage.imputedPhot.4gp", var_name)) {
  ExpCoef1 <- round(exp(model1_summary$coefficients[i, 1]), 3)
  Lower95 <- round(model1_summary$conf.int[i, 3], 3)
  Upper95 <- round(model1_summary$conf.int[i, 4], 3)
  PValue1 <- round(model1_summary$coefficients[i, 5], 3)
  ExpCoefWithCI <- paste0(ExpCoef1, " (", Lower95, " - ", Upper95, "), ", PValue1)
  results <- rbind(results, data.frame(Model = "Model 1",Nevent = model1_summary$nevent,N = model1_summary$n,ExpCoefWithCI = ExpCoefWithCI))}}
rm(cox.nightlightAverage.imputedPhot.FullAdjusted)
cox.nightlightAverage.imputedPhot.FullAdjusted <- coxph(Surv(FUduration.acti.BreastCancer.Mortality.ICD10, Incidental.acti.BreastCancer.Mortality.ICD10) ~ nightlightAverage.imputedPhot.4gp+age.acti+sex31+ethnic.white21000.2gp+townsend.deprivation.index189+assessment.centre54+Final_Education_FULL+Final_BMI_categories_FULL+Final_Healthy_diet_score_FULL+Final_Smoking_status_FULL+Final_Alcohol_frequency_categories_FULL+acc_sleep_dur_AD_mn.3gp+Family.history.cancer+photoperiod+MVPA1005M400.Weekly.0.23, data = light.cancer.mortality1219)
model2_summary <- summary(cox.nightlightAverage.imputedPhot.FullAdjusted)
for (i in 1:nrow(model2_summary$coefficients)) {
  var_name <- rownames(model2_summary$coefficients)[i]
  if (grepl("nightlightAverage.imputedPhot.4gp", var_name)) {
    ExpCoef1 <- round(exp(model2_summary$coefficients[i, 1]), 3)
    Lower95 <- round(model2_summary$conf.int[i, 3], 3)
    Upper95 <- round(model2_summary$conf.int[i, 4], 3)
    PValue1 <- round(model2_summary$coefficients[i, 5], 3)
    ExpCoefWithCI <- paste0(ExpCoef1, " (", Lower95, " - ", Upper95, "), ", PValue1)
    results <- rbind(results, data.frame(Model = "Model 2",Nevent = model2_summary$nevent,N = model2_summary$n,ExpCoefWithCI = ExpCoefWithCI))}}
rm(cox.nightlightAverage.imputedPhot.FullAdjusted)
cox.nightlightAverage.imputedPhot.FullAdjusted <- coxph(Surv(FUduration.acti.BreastCancer.Mortality.ICD10, Incidental.acti.BreastCancer.Mortality.ICD10) ~ nightlightAverage.imputedPhot.4gp+age.acti+sex31+ethnic.white21000.2gp+townsend.deprivation.index189+assessment.centre54+Final_Education_FULL+Final_BMI_categories_FULL+Final_Healthy_diet_score_FULL+Final_Smoking_status_FULL+Final_Alcohol_frequency_categories_FULL+acc_sleep_dur_AD_mn.3gp+Family.history.cancer+photoperiod+MVPA1005M400.Weekly.0.23, data = light.cancer.mortality1219)
model3_summary <- summary(cox.nightlightAverage.imputedPhot.FullAdjusted)
for (i in 1:nrow(model3_summary$coefficients)) { var_name <- rownames(model3_summary$coefficients)[i]
if (grepl("nightlightAverage.imputedPhot.4gp", var_name)) {
  ExpCoef1 <- round(exp(model3_summary$coefficients[i, 1]), 3)
  Lower95 <- round(model3_summary$conf.int[i, 3], 3)
  Upper95 <- round(model3_summary$conf.int[i, 4], 3)
  PValue1 <- round(model3_summary$coefficients[i, 5], 3)
  ExpCoefWithCI <- paste0(ExpCoef1, " (", Lower95, " - ", Upper95, "), ", PValue1)
  results <- rbind(results, data.frame(Model = "Model 3",Nevent = model3_summary$nevent,N = model3_summary$n,ExpCoefWithCI = ExpCoefWithCI))}}
rm(cox.nightlightAverage.imputedPhot.FullAdjusted)
write.csv(results, "nightlight.BreastCancer.mortality.sw.baseline.csv", row.names = FALSE)
#Day Light 
results <- data.frame(Model = character(0),Nevent = integer(0),N = integer(0),ExpCoefWithCI = character(0),stringsAsFactors = FALSE)
cox.daylightAverage.imputedPhot.FullAdjusted <- coxph(Surv(FUduration.acti.BreastCancer.Mortality.ICD10, Incidental.acti.BreastCancer.Mortality.ICD10) ~ daylightAverage.imputedPhot.4gp+age.acti+sex31, data = light.cancer.mortality1219)
model1_summary <- summary(cox.daylightAverage.imputedPhot.FullAdjusted)
for (i in 1:nrow(model1_summary$coefficients)) {var_name <- rownames(model1_summary$coefficients)[i]
if (grepl("daylightAverage.imputedPhot.4gp", var_name)) {
  ExpCoef1 <- round(exp(model1_summary$coefficients[i, 1]), 3)
  Lower95 <- round(model1_summary$conf.int[i, 3], 3)
  Upper95 <- round(model1_summary$conf.int[i, 4], 3)
  PValue1 <- round(model1_summary$coefficients[i, 5], 3)
  ExpCoefWithCI <- paste0(ExpCoef1, " (", Lower95, " - ", Upper95, "), ", PValue1)
  results <- rbind(results, data.frame(Model = "Model 1",Nevent = model1_summary$nevent,N = model1_summary$n,ExpCoefWithCI = ExpCoefWithCI))}}
rm(cox.daylightAverage.imputedPhot.FullAdjusted)
cox.daylightAverage.imputedPhot.FullAdjusted <- coxph(Surv(FUduration.acti.BreastCancer.Mortality.ICD10, Incidental.acti.BreastCancer.Mortality.ICD10) ~ daylightAverage.imputedPhot.4gp+age.acti+sex31+ethnic.white21000.2gp+townsend.deprivation.index189+assessment.centre54+Final_Education_FULL+Final_BMI_categories_FULL+Final_Healthy_diet_score_FULL+Final_Smoking_status_FULL+Final_Alcohol_frequency_categories_FULL+acc_sleep_dur_AD_mn.3gp+Family.history.cancer+photoperiod+MVPA1005M400.Weekly.0.23, data = light.cancer.mortality1219)
model2_summary <- summary(cox.daylightAverage.imputedPhot.FullAdjusted)
for (i in 1:nrow(model2_summary$coefficients)) {
  var_name <- rownames(model2_summary$coefficients)[i]
  if (grepl("daylightAverage.imputedPhot.4gp", var_name)) {
    ExpCoef1 <- round(exp(model2_summary$coefficients[i, 1]), 3)
    Lower95 <- round(model2_summary$conf.int[i, 3], 3)
    Upper95 <- round(model2_summary$conf.int[i, 4], 3)
    PValue1 <- round(model2_summary$coefficients[i, 5], 3)
    ExpCoefWithCI <- paste0(ExpCoef1, " (", Lower95, " - ", Upper95, "), ", PValue1)
    results <- rbind(results, data.frame(Model = "Model 2",Nevent = model2_summary$nevent,N = model2_summary$n,ExpCoefWithCI = ExpCoefWithCI))}}
rm(cox.daylightAverage.imputedPhot.FullAdjusted)
cox.daylightAverage.imputedPhot.FullAdjusted <- coxph(Surv(FUduration.acti.BreastCancer.Mortality.ICD10, Incidental.acti.BreastCancer.Mortality.ICD10) ~ daylightAverage.imputedPhot.4gp+age.acti+sex31+ethnic.white21000.2gp+townsend.deprivation.index189+assessment.centre54+Final_Education_FULL+Final_BMI_categories_FULL+Final_Healthy_diet_score_FULL+Final_Smoking_status_FULL+Final_Alcohol_frequency_categories_FULL++acc_sleep_dur_AD_mn.3gp+Family.history.cancer+photoperiod+MVPA1005M400.Weekly.0.23, data = light.cancer.mortality1219)
model3_summary <- summary(cox.daylightAverage.imputedPhot.FullAdjusted)
for (i in 1:nrow(model3_summary$coefficients)) { var_name <- rownames(model3_summary$coefficients)[i]
if (grepl("daylightAverage.imputedPhot.4gp", var_name)) {
  ExpCoef1 <- round(exp(model3_summary$coefficients[i, 1]), 3)
  Lower95 <- round(model3_summary$conf.int[i, 3], 3)
  Upper95 <- round(model3_summary$conf.int[i, 4], 3)
  PValue1 <- round(model3_summary$coefficients[i, 5], 3)
  ExpCoefWithCI <- paste0(ExpCoef1, " (", Lower95, " - ", Upper95, "), ", PValue1)
  results <- rbind(results, data.frame(Model = "Model 3",Nevent = model3_summary$nevent,N = model3_summary$n,ExpCoefWithCI = ExpCoefWithCI))}}
rm(cox.daylightAverage.imputedPhot.FullAdjusted)
write.csv(results, "daylight.BreastCancer.mortality.sw.baseline.csv", row.names = FALSE)
library(rms)
library(tidyverse)
library(lubridate)
library(cowplot)
library(ggsci)
library(ggpubr)
library(survival)
library(survminer)
library(plyr)
library(Rmisc)
library(scales)
library(ggplot2)
library(psych) 
library(dplyr)
install.packages("Hmisc", repos = "https://cloud.r-project.org/", dependencies = TRUE)

colnames(light.cancer110)
complete.light.cancer1128 <- read.csv("D:/light-cancer/complete.light.cancer1128.csv")
light.cancer1224 <- read.csv("D:/light-cancer/light.cancer1224.csv")



light.cancer110<-light.cancer1224
library(dplyr)
light.cancer110<-light.cancer1224
# 根据四分位数分组
light.cancer110$daylightAverage.imputedPhot.4gp <- cut(light.cancer110$daylightAverage.imputedPhot, breaks = quantile(light.cancer110$daylightAverage.imputedPhot, probs = seq(0, 1, 0.25), na.rm = TRUE),
                                                         labels = c("1", "2", "3", "4"), include.lowest = TRUE)
table(light.cancer110$daylightAverage.imputedPhot.4gp)

light.cancer110$nightlightAverage.imputedPhot.4gp <- cut(light.cancer110$nightlightAverage.imputedPhot, breaks = quantile(light.cancer110$nightlightAverage.imputedPhot, probs = seq(0, 1, 0.25), na.rm = TRUE),
                                                           labels = c("1", "2", "3", "4"), include.lowest = TRUE)
table(light.cancer110$nightlightAverage.imputedPhot.4gp)
write.csv(light.cancer110, "light.cancer110.csv", row.names = FALSE)

frq(light.cancer110$Family.history.cancer)
light.cancer110$Family.history.cancer[light.cancer110$Family.history.cancer == 1.5] <- 1

#Change data variables
light.cancer110$daylightAverage.imputedPhot.4gp <- factor(light.cancer110$daylightAverage.imputedPhot.4gp)
light.cancer110$nightlightAverage.imputedPhot.4gp <- factor(light.cancer110$nightlightAverage.imputedPhot.4gp)
light.cancer110$age.acti <- as.numeric(light.cancer110$age.acti)
light.cancer110$sex31 <- as.numeric(light.cancer110$sex31)
light.cancer110$ethnic.white21000.2gp <- as.numeric(light.cancer110$ethnic.white21000.2gp)
light.cancer110$assessment.centre54 <- as.numeric(light.cancer110$assessment.centre54)
light.cancer110$Final_Education_FULL <- as.numeric(light.cancer110$Final_Education_FULL)
light.cancer110$Depression.comorbidities.FINAL <- as.numeric(light.cancer110$Depression.comorbidities.FINAL)
light.cancer110$CVDs.comorbidities.Baseline <- as.numeric(light.cancer110$CVDs.comorbidities.Baseline)
light.cancer110$Hypertension.comorbidities.FINAL <- as.numeric(light.cancer110$Hypertension.comorbidities.FINAL)
light.cancer110$Diabetes.comorbidities.FINAL <- as.numeric(light.cancer110$Diabetes.comorbidities.FINAL)
light.cancer110$start.time.of.wear90010.season <- factor(light.cancer110$start.time.of.wear90010.season)
light.cancer110$Final_Healthy_diet_score_FULL <- as.numeric(light.cancer110$Final_Healthy_diet_score_FULL)
light.cancer110$Final_Smoking_status_FULL <- as.numeric(light.cancer110$Final_Smoking_status_FULL)
light.cancer110$Final_Alcohol_frequency_categories_FULL <- as.numeric(light.cancer110$Final_Alcohol_frequency_categories_FULL)
light.cancer110$Final_BMI_categories_FULL <- as.numeric(light.cancer110$Final_BMI_categories_FULL)
light.cancer110$Family.history.cancer <- as.numeric(light.cancer110$Family.history.cancer)
light.cancer110$photoperiod  <- as.numeric(light.cancer110$photoperiod)
light.cancer110$acc_sleep_dur_AD_mn.3gp  <- as.numeric(light.cancer110$acc_sleep_dur_AD_mn.3gp)
light.cancer110$Chronotype  <- as.numeric(light.cancer110$Chronotype)

quantile_value <- quantile(light.cancer110$daylightAverage.imputedPhot, 0.80)
light.cancer110$daylightAverage.imputedPhot.2gp <- ifelse(light.cancer110$daylightAverage.imputedPhot <= quantile_value, "1", "2")
table(light.cancer110$daylightAverage.imputedPhot.2gp)

quantile_value <- quantile(light.cancer110$daylightduration5000.imputedPhot, 0.80)
light.cancer110$daylightduration5000.imputedPhot.2gp <- ifelse(light.cancer110$daylightduration5000.imputedPhot <= quantile_value, "1", "2")
table(light.cancer110$daylightduration5000.imputedPhot.2gp)

frq(light.cancer110$nightlightAverage.imputedPhot)

library(dplyr)

light.cancer110_filtered <- light.cancer110 %>%
  filter(nightlightAverage.imputedPhot <= 200)

#2.RCS curve
colnames(light.cancer110_filtered)
summary(light.cancer110_filtered$nightlightAverage.imputedPhot)
histogram(light.cancer110_filtered$nightlightAverage.imputedPhot)
describe(light.cancer110_filtered$nightlightAverage.imputedPhot)
hist(light.cancer110_filtered$nightlightAverage.imputedPhot, freq=T, col = "#08c2f5",  ylim = c(0,14000), xlim = c(0, 8), breaks = 100)
ggplot(light.cancer110_filtered, aes(nightlightAverage.imputedPhot))+
  geom_histogram(binwidth = 0.01, fill="gray50")
describe(light.cancer110_filtered$nightlightAverage.imputedPhot)
nightlightAverage.imputedPhot.50perCutoff <- quantile(light.cancer110_filtered$nightlightAverage.imputedPhot,c(0.20))
nightlightAverage.imputedPhot.50perCutoff
dd <-datadist(light.cancer110_filtered)
options(datadist='dd')
dd$limits$nightlightAverage.imputedPhot[2] <- nightlightAverage.imputedPhot.50perCutoff
fit.agesex <- cph(Surv(FUduration.acti.Gastrointestinal.Mortality.ICD10, Incidental.acti.Gastrointestinal.Mortality.ICD10) ~ rcs(nightlightAverage.imputedPhot,4) + age.acti + sex31, data=light.cancer110_filtered)
HR.agesex <-Predict(fit.agesex, nightlightAverage.imputedPhot, fun=exp, ref.zero = TRUE)
fit.agesexOthers <- cph(Surv(FUduration.acti.Gastrointestinal.Mortality.ICD10, Incidental.acti.Gastrointestinal.Mortality.ICD10) ~ rcs(nightlightAverage.imputedPhot,4) 
                        +age.acti
                        +sex31
                        +ethnic.white21000.2gp
                        +townsend.deprivation.index189
                        +assessment.centre54
                        +Final_Education_FULL
                        +Final_BMI_categories_FULL
                        +Final_Healthy_diet_score_FULL
                        +Final_Smoking_status_FULL
                        +Final_Alcohol_frequency_categories_FULL
                        +photoperiod
                        +MVPA1005M400.Weekly.0.23
                        +acc_sleep_dur_AD_mn.3gp
                        +Family.history.cancer
                        ,data=light.cancer110_filtered)
#linear and nonlinear
HR.agesexOthers <-Predict(fit.agesexOthers, nightlightAverage.imputedPhot, fun=exp, ref.zero = TRUE)
# Plotting HR estimates with modified X-axis to reflect nightlightAverage.imputedPhot at 0
ggplot() +
  geom_line(data = HR.agesex, aes(nightlightAverage.imputedPhot, yhat, linetype = "Model 1"), linewidth = 1, color = "#ED8828") +
  geom_line(data = HR.agesexOthers, aes(nightlightAverage.imputedPhot, yhat, linetype = "Model 3"), linewidth = 1, color = "#08c2f5") +
  
  # Add confidence intervals with different colors
  geom_ribbon(data = HR.agesex, aes(nightlightAverage.imputedPhot, ymin = lower, ymax = upper), 
              alpha = 0.3, fill = "#ED8828") +  
  geom_ribbon(data = HR.agesexOthers, aes(nightlightAverage.imputedPhot, ymin = lower, ymax = upper), 
              alpha = 0.3, fill = "#08c2f5") +  
  
  # Adjust theme and labels
  theme(legend.title = element_text(size = 16, face = "bold"),
        legend.direction = "vertical", legend.position = c(0.5, 0.9), 
        text = element_text(size = 12)) + 
  
  # Adjust linetype for models
  scale_linetype_manual(name = "Model", breaks = c("Model 1", "Model 3"), values = c("dashed", "solid")) +
  labs(x = "nightlightAverage.imputedPhot", y = "HR for Gastrointestinal.Mortality") +
  
  # Adjust x and y axis limits
  scale_x_continuous(limits = c(0, 100), breaks = c(0,50,100)) + 
  scale_y_continuous(limits = c(0.5, 1.5), breaks = c(0.5,1.0,1.5)) + 
  
  # Draw horizontal line at HR = 1 (i.e., reference value) at x=0
  geom_hline(yintercept = 1, linetype = 1, linewidth = 1, colour = "gray50") +
  
  # Enhance theme appearance
  theme_pubr(base_size = 18, legend = c(0.6, 1))

anova(fit.agesexOthers)

mean(light.cancer110$age.acti)
min(light.cancer110$age.acti)
max(light.cancer110$age.acti)
library(sjmisc)
frq(light.cancer110$sex31)

Chronotype <- read.csv("D:/light-cancer/Chronotype.csv")
light.cancer110<-merge(light.cancer110,Chronotype, by ="eid", all.x = TRUE)

#Cox regression 
#model 1:age.acti+sex31
#model 2:age.acti+sex31+ethnic.white21000.2gp+townsend.deprivation.index189+assessment.centre54+Final_Education_FULL+Final_BMI_categories_FULL+Final_Healthy_diet_score_FULL+Final_Smoking_status_FULL+Final_Alcohol_frequency_categories_FULL
#model 3:age.acti+sex31+ethnic.white21000.2gp+townsend.deprivation.index189+assessment.centre54+Final_Education_FULL+Final_BMI_categories_FULL+Final_Healthy_diet_score_FULL+Final_Smoking_status_FULL+Final_Alcohol_frequency_categories_FULL+start.time.of.wear90010.month+photoperiod+MVPA1005M400.Weekly.0.23+acc_sleep_dur_AD_mn.3gp+Family.history.cancer+Chronotype
library(writexl)
colnames(light.cancer110_filtered)
quantile_value <- quantile(light.cancer110_filtered$nightlightAverage.imputedPhot, 0.80)
light.cancer110_filtered$nightlightAverage.imputedPhot.2gp <- ifelse(light.cancer110_filtered$nightlightAverage.imputedPhot <= quantile_value, "1", "2")
table(light.cancer110_filtered$nightlightAverage.imputedPhot.2gp)

#1.Main analysis
#2gp-daylightduration5000.imputedPhot
results <- data.frame(Model = character(0), Nevent = integer(0), N = integer(0), ExpCoef1 = character(0))
# Model 1
cox.daylightduration5000.imputedPhot.FullAdjusted <- coxph(Surv(FUduration.acti.Gastrointestinal.HDC.ICD10, Incidental.acti.Gastrointestinal.HDC.ICD10) ~ daylightduration5000.imputedPhot.2gp+age.acti+sex31, data = light.cancer110)
model1_summary <- summary(cox.daylightduration5000.imputedPhot.FullAdjusted)
ExpCoef1_with_CI <- paste0(round(exp(model1_summary$coefficients[1, 1]), 3), " (", round(model1_summary$conf.int[1, 3], 3), " - ", round(model1_summary$conf.int[1, 4], 3), "), ", round(model1_summary$coefficients[1, 5], 3))
results <- rbind(results, data.frame(Model = "Model 1",Nevent = model1_summary$nevent,N = model1_summary$n,ExpCoef1 = ExpCoef1_with_CI))
rm(cox.daylightduration5000.imputedPhot.FullAdjusted)
# Model 2
cox.daylightduration5000.imputedPhot.FullAdjusted <- coxph(Surv(FUduration.acti.Gastrointestinal.HDC.ICD10, Incidental.acti.Gastrointestinal.HDC.ICD10) ~ daylightduration5000.imputedPhot.2gp+age.acti+sex31+ethnic.white21000.2gp+townsend.deprivation.index189+assessment.centre54+Final_Education_FULL+Final_BMI_categories_FULL+Final_Healthy_diet_score_FULL+Final_Smoking_status_FULL+Final_Alcohol_frequency_categories_FULL+start.time.of.wear90010.month, data = light.cancer110)
model2_summary <- summary(cox.daylightduration5000.imputedPhot.FullAdjusted)
ExpCoef1_with_CI <- paste0(round(exp(model2_summary$coefficients[1, 1]), 3), " (", round(model2_summary$conf.int[1, 3], 3), " - ", round(model2_summary$conf.int[1, 4], 3), "), ", round(model2_summary$coefficients[1, 5], 3))
results <- rbind(results, data.frame(Model = "Model 2",Nevent = model2_summary$nevent,N = model2_summary$n,ExpCoef1 = ExpCoef1_with_CI))
rm(cox.daylightduration5000.imputedPhot.FullAdjusted)
# Model 3
cox.daylightduration5000.imputedPhot.FullAdjusted <- coxph(Surv(FUduration.acti.Gastrointestinal.HDC.ICD10, Incidental.acti.Gastrointestinal.HDC.ICD10) ~ daylightduration5000.imputedPhot.2gp+age.acti+sex31+ethnic.white21000.2gp+townsend.deprivation.index189+assessment.centre54+Final_Education_FULL+Final_BMI_categories_FULL+Final_Healthy_diet_score_FULL+Final_Smoking_status_FULL+Final_Alcohol_frequency_categories_FULL+start.time.of.wear90010.month+photoperiod+MVPA1005M400.Weekly.0.23+acc_sleep_dur_AD_mn.3gp+Family.history.cancer+Chronotype, data = light.cancer110)
model3_summary <- summary(cox.daylightduration5000.imputedPhot.FullAdjusted)
ExpCoef1_with_CI <- paste0(round(exp(model3_summary$coefficients[1, 1]), 3), " (", round(model3_summary$conf.int[1, 3], 3), " - ", round(model3_summary$conf.int[1, 4], 3), "), ", round(model3_summary$coefficients[1, 5], 3))
results <- rbind(results, data.frame(Model = "Model 3",Nevent = model3_summary$nevent,N = model3_summary$n,ExpCoef1 = ExpCoef1_with_CI))
rm(cox.daylightduration5000.imputedPhot.FullAdjusted)
write.csv(results, "daylightduration5000.imputedPhot-Gastrointestinal.HDC.csv", row.names = FALSE)

#2gp-daylightduration5000.imputedPhot
results <- data.frame(Model = character(0), Nevent = integer(0), N = integer(0), ExpCoef1 = character(0))
# Model 1
cox.daylightduration5000.imputedPhot.FullAdjusted <- coxph(Surv(FUduration.acti.Gastrointestinal.Mortality.ICD10, Incidental.acti.Gastrointestinal.Mortality.ICD10) ~ daylightduration5000.imputedPhot.2gp+age.acti+sex31, data = light.cancer110)
model1_summary <- summary(cox.daylightduration5000.imputedPhot.FullAdjusted)
ExpCoef1_with_CI <- paste0(round(exp(model1_summary$coefficients[1, 1]), 3), " (", round(model1_summary$conf.int[1, 3], 3), " - ", round(model1_summary$conf.int[1, 4], 3), "), ", round(model1_summary$coefficients[1, 5], 3))
results <- rbind(results, data.frame(Model = "Model 1",Nevent = model1_summary$nevent,N = model1_summary$n,ExpCoef1 = ExpCoef1_with_CI))
rm(cox.daylightduration5000.imputedPhot.FullAdjusted)
# Model 2
cox.daylightduration5000.imputedPhot.FullAdjusted <- coxph(Surv(FUduration.acti.Gastrointestinal.Mortality.ICD10, Incidental.acti.Gastrointestinal.Mortality.ICD10) ~ daylightduration5000.imputedPhot.2gp+age.acti+sex31+ethnic.white21000.2gp+townsend.deprivation.index189+assessment.centre54+Final_Education_FULL+Final_BMI_categories_FULL+Final_Healthy_diet_score_FULL+Final_Smoking_status_FULL+Final_Alcohol_frequency_categories_FULL+start.time.of.wear90010.month, data = light.cancer110)
model2_summary <- summary(cox.daylightduration5000.imputedPhot.FullAdjusted)
ExpCoef1_with_CI <- paste0(round(exp(model2_summary$coefficients[1, 1]), 3), " (", round(model2_summary$conf.int[1, 3], 3), " - ", round(model2_summary$conf.int[1, 4], 3), "), ", round(model2_summary$coefficients[1, 5], 3))
results <- rbind(results, data.frame(Model = "Model 2",Nevent = model2_summary$nevent,N = model2_summary$n,ExpCoef1 = ExpCoef1_with_CI))
rm(cox.daylightduration5000.imputedPhot.FullAdjusted)
# Model 3
cox.daylightduration5000.imputedPhot.FullAdjusted <- coxph(Surv(FUduration.acti.Gastrointestinal.Mortality.ICD10, Incidental.acti.Gastrointestinal.Mortality.ICD10) ~ daylightduration5000.imputedPhot.2gp+age.acti+sex31+ethnic.white21000.2gp+townsend.deprivation.index189+assessment.centre54+Final_Education_FULL+Final_BMI_categories_FULL+Final_Healthy_diet_score_FULL+Final_Smoking_status_FULL+Final_Alcohol_frequency_categories_FULL+start.time.of.wear90010.month+photoperiod+MVPA1005M400.Weekly.0.23+acc_sleep_dur_AD_mn.3gp+Family.history.cancer+Chronotype, data = light.cancer110)
model3_summary <- summary(cox.daylightduration5000.imputedPhot.FullAdjusted)
ExpCoef1_with_CI <- paste0(round(exp(model3_summary$coefficients[1, 1]), 3), " (", round(model3_summary$conf.int[1, 3], 3), " - ", round(model3_summary$conf.int[1, 4], 3), "), ", round(model3_summary$coefficients[1, 5], 3))
results <- rbind(results, data.frame(Model = "Model 3",Nevent = model3_summary$nevent,N = model3_summary$n,ExpCoef1 = ExpCoef1_with_CI))
rm(cox.daylightduration5000.imputedPhot.FullAdjusted)
write.csv(results, "daylightduration5000.imputedPhot-Gastrointestinal.Mortality.csv", row.names = FALSE)

#1.Main analysis---Colorectal cancer
#2gp-daylightduration5000.imputedPhot
results <- data.frame(Model = character(0), Nevent = integer(0), N = integer(0), ExpCoef1 = character(0))
# Model 1
cox.daylightduration5000.imputedPhot.FullAdjusted <- coxph(Surv(FUduration.acti.ColorectalCancer.HDC.ICD10, Incidental.acti.ColorectalCancer.HDC.ICD10) ~ daylightduration5000.imputedPhot.2gp+age.acti+sex31, data = light.cancer110)
model1_summary <- summary(cox.daylightduration5000.imputedPhot.FullAdjusted)
ExpCoef1_with_CI <- paste0(round(exp(model1_summary$coefficients[1, 1]), 3), " (", round(model1_summary$conf.int[1, 3], 3), " - ", round(model1_summary$conf.int[1, 4], 3), "), ", round(model1_summary$coefficients[1, 5], 3))
results <- rbind(results, data.frame(Model = "Model 1",Nevent = model1_summary$nevent,N = model1_summary$n,ExpCoef1 = ExpCoef1_with_CI))
rm(cox.daylightduration5000.imputedPhot.FullAdjusted)
# Model 2
cox.daylightduration5000.imputedPhot.FullAdjusted <- coxph(Surv(FUduration.acti.ColorectalCancer.HDC.ICD10, Incidental.acti.ColorectalCancer.HDC.ICD10) ~ daylightduration5000.imputedPhot.2gp+age.acti+sex31+ethnic.white21000.2gp+townsend.deprivation.index189+assessment.centre54+Final_Education_FULL+Final_BMI_categories_FULL+Final_Healthy_diet_score_FULL+Final_Smoking_status_FULL+Final_Alcohol_frequency_categories_FULL+start.time.of.wear90010.month, data = light.cancer110)
model2_summary <- summary(cox.daylightduration5000.imputedPhot.FullAdjusted)
ExpCoef1_with_CI <- paste0(round(exp(model2_summary$coefficients[1, 1]), 3), " (", round(model2_summary$conf.int[1, 3], 3), " - ", round(model2_summary$conf.int[1, 4], 3), "), ", round(model2_summary$coefficients[1, 5], 3))
results <- rbind(results, data.frame(Model = "Model 2",Nevent = model2_summary$nevent,N = model2_summary$n,ExpCoef1 = ExpCoef1_with_CI))
rm(cox.daylightduration5000.imputedPhot.FullAdjusted)
# Model 3
cox.daylightduration5000.imputedPhot.FullAdjusted <- coxph(Surv(FUduration.acti.ColorectalCancer.HDC.ICD10, Incidental.acti.ColorectalCancer.HDC.ICD10) ~ daylightduration5000.imputedPhot.2gp+age.acti+sex31+ethnic.white21000.2gp+townsend.deprivation.index189+assessment.centre54+Final_Education_FULL+Final_BMI_categories_FULL+Final_Healthy_diet_score_FULL+Final_Smoking_status_FULL+Final_Alcohol_frequency_categories_FULL+start.time.of.wear90010.month+photoperiod+MVPA1005M400.Weekly.0.23+acc_sleep_dur_AD_mn.3gp+Family.history.cancer+Chronotype, data = light.cancer110)
model3_summary <- summary(cox.daylightduration5000.imputedPhot.FullAdjusted)
ExpCoef1_with_CI <- paste0(round(exp(model3_summary$coefficients[1, 1]), 3), " (", round(model3_summary$conf.int[1, 3], 3), " - ", round(model3_summary$conf.int[1, 4], 3), "), ", round(model3_summary$coefficients[1, 5], 3))
results <- rbind(results, data.frame(Model = "Model 3",Nevent = model3_summary$nevent,N = model3_summary$n,ExpCoef1 = ExpCoef1_with_CI))
rm(cox.daylightduration5000.imputedPhot.FullAdjusted)
write.csv(results, "daylightduration5000.imputedPhot-ColorectalCancer.HDC.csv", row.names = FALSE)

#2gp-daylightduration5000.imputedPhot
results <- data.frame(Model = character(0), Nevent = integer(0), N = integer(0), ExpCoef1 = character(0))
# Model 1
cox.daylightduration5000.imputedPhot.FullAdjusted <- coxph(Surv(FUduration.acti.ColorectalCancer.Mortality.ICD10, Incidental.acti.ColorectalCancer.Mortality.ICD10) ~ daylightduration5000.imputedPhot.2gp+age.acti+sex31, data = light.cancer110)
model1_summary <- summary(cox.daylightduration5000.imputedPhot.FullAdjusted)
ExpCoef1_with_CI <- paste0(round(exp(model1_summary$coefficients[1, 1]), 3), " (", round(model1_summary$conf.int[1, 3], 3), " - ", round(model1_summary$conf.int[1, 4], 3), "), ", round(model1_summary$coefficients[1, 5], 3))
results <- rbind(results, data.frame(Model = "Model 1",Nevent = model1_summary$nevent,N = model1_summary$n,ExpCoef1 = ExpCoef1_with_CI))
rm(cox.daylightduration5000.imputedPhot.FullAdjusted)
# Model 2
cox.daylightduration5000.imputedPhot.FullAdjusted <- coxph(Surv(FUduration.acti.ColorectalCancer.Mortality.ICD10, Incidental.acti.ColorectalCancer.Mortality.ICD10) ~ daylightduration5000.imputedPhot.2gp+age.acti+sex31+ethnic.white21000.2gp+townsend.deprivation.index189+assessment.centre54+Final_Education_FULL+Final_BMI_categories_FULL+Final_Healthy_diet_score_FULL+Final_Smoking_status_FULL+Final_Alcohol_frequency_categories_FULL+start.time.of.wear90010.month, data = light.cancer110)
model2_summary <- summary(cox.daylightduration5000.imputedPhot.FullAdjusted)
ExpCoef1_with_CI <- paste0(round(exp(model2_summary$coefficients[1, 1]), 3), " (", round(model2_summary$conf.int[1, 3], 3), " - ", round(model2_summary$conf.int[1, 4], 3), "), ", round(model2_summary$coefficients[1, 5], 3))
results <- rbind(results, data.frame(Model = "Model 2",Nevent = model2_summary$nevent,N = model2_summary$n,ExpCoef1 = ExpCoef1_with_CI))
rm(cox.daylightduration5000.imputedPhot.FullAdjusted)
# Model 3
cox.daylightduration5000.imputedPhot.FullAdjusted <- coxph(Surv(FUduration.acti.ColorectalCancer.Mortality.ICD10, Incidental.acti.ColorectalCancer.Mortality.ICD10) ~ daylightduration5000.imputedPhot.2gp+age.acti+sex31+ethnic.white21000.2gp+townsend.deprivation.index189+assessment.centre54+Final_Education_FULL+Final_BMI_categories_FULL+Final_Healthy_diet_score_FULL+Final_Smoking_status_FULL+Final_Alcohol_frequency_categories_FULL+start.time.of.wear90010.month+photoperiod+MVPA1005M400.Weekly.0.23+acc_sleep_dur_AD_mn.3gp+Family.history.cancer+Chronotype, data = light.cancer110)
model3_summary <- summary(cox.daylightduration5000.imputedPhot.FullAdjusted)
ExpCoef1_with_CI <- paste0(round(exp(model3_summary$coefficients[1, 1]), 3), " (", round(model3_summary$conf.int[1, 3], 3), " - ", round(model3_summary$conf.int[1, 4], 3), "), ", round(model3_summary$coefficients[1, 5], 3))
results <- rbind(results, data.frame(Model = "Model 3",Nevent = model3_summary$nevent,N = model3_summary$n,ExpCoef1 = ExpCoef1_with_CI))
rm(cox.daylightduration5000.imputedPhot.FullAdjusted)
write.csv(results, "daylightduration5000.imputedPhot-ColorectalCancer.Mortality.csv", row.names = FALSE)

#1.Main analysis---Pancreas cancer
#2gp-daylightduration5000.imputedPhot
results <- data.frame(Model = character(0), Nevent = integer(0), N = integer(0), ExpCoef1 = character(0))
# Model 1
cox.daylightduration5000.imputedPhot.FullAdjusted <- coxph(Surv(FUduration.acti.Pancreas.HDC.ICD10, Incidental.acti.Pancreas.HDC.ICD10) ~ daylightduration5000.imputedPhot.2gp+age.acti+sex31, data = light.cancer110)
model1_summary <- summary(cox.daylightduration5000.imputedPhot.FullAdjusted)
ExpCoef1_with_CI <- paste0(round(exp(model1_summary$coefficients[1, 1]), 3), " (", round(model1_summary$conf.int[1, 3], 3), " - ", round(model1_summary$conf.int[1, 4], 3), "), ", round(model1_summary$coefficients[1, 5], 3))
results <- rbind(results, data.frame(Model = "Model 1",Nevent = model1_summary$nevent,N = model1_summary$n,ExpCoef1 = ExpCoef1_with_CI))
rm(cox.daylightduration5000.imputedPhot.FullAdjusted)
# Model 2
cox.daylightduration5000.imputedPhot.FullAdjusted <- coxph(Surv(FUduration.acti.Pancreas.HDC.ICD10, Incidental.acti.Pancreas.HDC.ICD10) ~ daylightduration5000.imputedPhot.2gp+age.acti+sex31+ethnic.white21000.2gp+townsend.deprivation.index189+assessment.centre54+Final_Education_FULL+Final_BMI_categories_FULL+Final_Healthy_diet_score_FULL+Final_Smoking_status_FULL+Final_Alcohol_frequency_categories_FULL+start.time.of.wear90010.month, data = light.cancer110)
model2_summary <- summary(cox.daylightduration5000.imputedPhot.FullAdjusted)
ExpCoef1_with_CI <- paste0(round(exp(model2_summary$coefficients[1, 1]), 3), " (", round(model2_summary$conf.int[1, 3], 3), " - ", round(model2_summary$conf.int[1, 4], 3), "), ", round(model2_summary$coefficients[1, 5], 3))
results <- rbind(results, data.frame(Model = "Model 2",Nevent = model2_summary$nevent,N = model2_summary$n,ExpCoef1 = ExpCoef1_with_CI))
rm(cox.daylightduration5000.imputedPhot.FullAdjusted)
# Model 3
cox.daylightduration5000.imputedPhot.FullAdjusted <- coxph(Surv(FUduration.acti.Pancreas.HDC.ICD10, Incidental.acti.Pancreas.HDC.ICD10) ~ daylightduration5000.imputedPhot.2gp+age.acti+sex31+ethnic.white21000.2gp+townsend.deprivation.index189+assessment.centre54+Final_Education_FULL+Final_BMI_categories_FULL+Final_Healthy_diet_score_FULL+Final_Smoking_status_FULL+Final_Alcohol_frequency_categories_FULL+start.time.of.wear90010.month+photoperiod+MVPA1005M400.Weekly.0.23+acc_sleep_dur_AD_mn.3gp+Family.history.cancer+Chronotype, data = light.cancer110)
model3_summary <- summary(cox.daylightduration5000.imputedPhot.FullAdjusted)
ExpCoef1_with_CI <- paste0(round(exp(model3_summary$coefficients[1, 1]), 3), " (", round(model3_summary$conf.int[1, 3], 3), " - ", round(model3_summary$conf.int[1, 4], 3), "), ", round(model3_summary$coefficients[1, 5], 3))
results <- rbind(results, data.frame(Model = "Model 3",Nevent = model3_summary$nevent,N = model3_summary$n,ExpCoef1 = ExpCoef1_with_CI))
rm(cox.daylightduration5000.imputedPhot.FullAdjusted)
write.csv(results, "daylightduration5000.imputedPhot-Pancreas.HDC.csv", row.names = FALSE)

#2gp-daylightduration5000.imputedPhot
results <- data.frame(Model = character(0), Nevent = integer(0), N = integer(0), ExpCoef1 = character(0))
# Model 1
cox.daylightduration5000.imputedPhot.FullAdjusted <- coxph(Surv(FUduration.acti.Pancreas.Mortality.ICD10, Incidental.acti.Pancreas.Mortality.ICD10) ~ daylightduration5000.imputedPhot.2gp+age.acti+sex31, data = light.cancer110)
model1_summary <- summary(cox.daylightduration5000.imputedPhot.FullAdjusted)
ExpCoef1_with_CI <- paste0(round(exp(model1_summary$coefficients[1, 1]), 3), " (", round(model1_summary$conf.int[1, 3], 3), " - ", round(model1_summary$conf.int[1, 4], 3), "), ", round(model1_summary$coefficients[1, 5], 3))
results <- rbind(results, data.frame(Model = "Model 1",Nevent = model1_summary$nevent,N = model1_summary$n,ExpCoef1 = ExpCoef1_with_CI))
rm(cox.daylightduration5000.imputedPhot.FullAdjusted)
# Model 2
cox.daylightduration5000.imputedPhot.FullAdjusted <- coxph(Surv(FUduration.acti.Pancreas.Mortality.ICD10, Incidental.acti.Pancreas.Mortality.ICD10) ~ daylightduration5000.imputedPhot.2gp+age.acti+sex31+ethnic.white21000.2gp+townsend.deprivation.index189+assessment.centre54+Final_Education_FULL+Final_BMI_categories_FULL+Final_Healthy_diet_score_FULL+Final_Smoking_status_FULL+Final_Alcohol_frequency_categories_FULL+start.time.of.wear90010.month, data = light.cancer110)
model2_summary <- summary(cox.daylightduration5000.imputedPhot.FullAdjusted)
ExpCoef1_with_CI <- paste0(round(exp(model2_summary$coefficients[1, 1]), 3), " (", round(model2_summary$conf.int[1, 3], 3), " - ", round(model2_summary$conf.int[1, 4], 3), "), ", round(model2_summary$coefficients[1, 5], 3))
results <- rbind(results, data.frame(Model = "Model 2",Nevent = model2_summary$nevent,N = model2_summary$n,ExpCoef1 = ExpCoef1_with_CI))
rm(cox.daylightduration5000.imputedPhot.FullAdjusted)
# Model 3
cox.daylightduration5000.imputedPhot.FullAdjusted <- coxph(Surv(FUduration.acti.Pancreas.Mortality.ICD10, Incidental.acti.Pancreas.Mortality.ICD10) ~ daylightduration5000.imputedPhot.2gp+age.acti+sex31+ethnic.white21000.2gp+townsend.deprivation.index189+assessment.centre54+Final_Education_FULL+Final_BMI_categories_FULL+Final_Healthy_diet_score_FULL+Final_Smoking_status_FULL+Final_Alcohol_frequency_categories_FULL+start.time.of.wear90010.month+photoperiod+MVPA1005M400.Weekly.0.23+acc_sleep_dur_AD_mn.3gp+Family.history.cancer+Chronotype, data = light.cancer110)
model3_summary <- summary(cox.daylightduration5000.imputedPhot.FullAdjusted)
ExpCoef1_with_CI <- paste0(round(exp(model3_summary$coefficients[1, 1]), 3), " (", round(model3_summary$conf.int[1, 3], 3), " - ", round(model3_summary$conf.int[1, 4], 3), "), ", round(model3_summary$coefficients[1, 5], 3))
results <- rbind(results, data.frame(Model = "Model 3",Nevent = model3_summary$nevent,N = model3_summary$n,ExpCoef1 = ExpCoef1_with_CI))
rm(cox.daylightduration5000.imputedPhot.FullAdjusted)
write.csv(results, "daylightduration5000.imputedPhot-Pancreas.Mortality.csv", row.names = FALSE)


#sensitivity analysis
#1.sensitivity analysis-unimputated data
colnames(light.cancer110)
colnames(light.cancer1128)
light.cancer.unimputed<-light.cancer110[,c('eid',
                                           'acc_sleep_midp_AD_mn.3gp')]
light.cancer.unimputed<-merge(light.cancer.unimputed, light.cancer1128, by= "eid", all.x = TRUE)
Q1 <- quantile(light.cancer1128$daylightAverage.imputedPhot, 0.25, na.rm = TRUE)
Q3 <- quantile(light.cancer1128$daylightAverage.imputedPhot, 0.75, na.rm = TRUE)
# 计算 IQR
IQR_value <- Q3 - Q1
lower_bound <- Q1 - 1.5 * IQR_value
upper_bound <- Q3 + 1.5 * IQR_value
extreme_values <- light.cancer1128$daylightAverage.imputedPhot < lower_bound | light.cancer1128$daylightAverage.imputedPhot > upper_bound
light.cancer1128day.average <- light.cancer1128[!extreme_values, ]
light.cancer.unimputed <-subset(light.cancer1128day.average, nightlightAverage.imputedPhot<= 1000)
colSums(is.na(light.cancer.unimputed))
colnames(light.cancer.unimputed)

light.cancer.unimputed<-light.cancer.unimputed

light.cancer.unimputed <- light.cancer.unimputed[!apply(light.cancer.unimputed[, 452:479], 1, function(x) any(is.na(x))), ]

quantile_value <- quantile(light.cancer.unimputed$daylightAverage.imputedPhot, 0.80)
light.cancer.unimputed$daylightAverage.imputedPhot.2gp <- ifelse(light.cancer.unimputed$daylightAverage.imputedPhot <= quantile_value, "1", "2")
table(light.cancer.unimputed$daylightAverage.imputedPhot.2gp)


write.csv(light.cancer.unimputed, "light.cancer.unimputed.csv", row.names = FALSE)

light.cancer.unimputed<- read.csv('D:/light-cancer/light.cancer.unimputed.csv')

light.month<-light.cancer110[,c('eid','start.time.of.wear90010.month')]
light.cancer.unimputed <- merge(light.cancer.unimputed, light.month, by = "eid", all.x = TRUE)
light.cancer.unimputed <- merge(light.cancer.unimputed, Chronotype, by = "eid", all.x = TRUE)

quantile_value <- quantile(light.cancer.unimputed$daylightduration5000.imputedPhot, 0.80)
light.cancer.unimputed$daylightduration5000.imputedPhot.2gp <- ifelse(light.cancer.unimputed$daylightduration5000.imputedPhot <= quantile_value, "1", "2")
table(light.cancer.unimputed$daylightduration5000.imputedPhot.2gp)

#2gp-daylightAverage.imputedPhot---GI incidence
results <- data.frame(Model = character(0), Nevent = integer(0), N = integer(0), ExpCoef1 = character(0))
# Model 1
cox.daylightAverage.imputedPhot.FullAdjusted <- coxph(Surv(FUduration.acti.Gastrointestinal.HDC.ICD10, Incidental.acti.Gastrointestinal.HDC.ICD10) ~ daylightAverage.imputedPhot.2gp+age.acti+sex31, data = light.cancer.unimputed)
model1_summary <- summary(cox.daylightAverage.imputedPhot.FullAdjusted)
ExpCoef1_with_CI <- paste0(round(exp(model1_summary$coefficients[1, 1]), 3), " (", round(model1_summary$conf.int[1, 3], 3), " - ", round(model1_summary$conf.int[1, 4], 3), "), ", round(model1_summary$coefficients[1, 5], 3))
results <- rbind(results, data.frame(Model = "Model 1",Nevent = model1_summary$nevent,N = model1_summary$n,ExpCoef1 = ExpCoef1_with_CI))
rm(cox.daylightAverage.imputedPhot.FullAdjusted)
# Model 2
cox.daylightAverage.imputedPhot.FullAdjusted <- coxph(Surv(FUduration.acti.Gastrointestinal.HDC.ICD10, Incidental.acti.Gastrointestinal.HDC.ICD10) ~ daylightAverage.imputedPhot.2gp+age.acti+sex31+ethnic.white21000.2gp+townsend.deprivation.index189+assessment.centre54+Final_Education_FULL+Final_BMI_categories_FULL+Final_Healthy_diet_score_FULL+Final_Smoking_status_FULL+Final_Alcohol_frequency_categories_FULL+start.time.of.wear90010.month, data = light.cancer.unimputed)
model2_summary <- summary(cox.daylightAverage.imputedPhot.FullAdjusted)
ExpCoef1_with_CI <- paste0(round(exp(model2_summary$coefficients[1, 1]), 3), " (", round(model2_summary$conf.int[1, 3], 3), " - ", round(model2_summary$conf.int[1, 4], 3), "), ", round(model2_summary$coefficients[1, 5], 3))
results <- rbind(results, data.frame(Model = "Model 2",Nevent = model2_summary$nevent,N = model2_summary$n,ExpCoef1 = ExpCoef1_with_CI))
rm(cox.daylightAverage.imputedPhot.FullAdjusted)
# Model 3
cox.daylightAverage.imputedPhot.FullAdjusted <- coxph(Surv(FUduration.acti.Gastrointestinal.HDC.ICD10, Incidental.acti.Gastrointestinal.HDC.ICD10) ~ daylightAverage.imputedPhot.2gp+age.acti+sex31+ethnic.white21000.2gp+townsend.deprivation.index189+assessment.centre54+Final_Education_FULL+Final_BMI_categories_FULL+Final_Healthy_diet_score_FULL+Final_Smoking_status_FULL+Final_Alcohol_frequency_categories_FULL+photoperiod+MVPA1005M400.Weekly.0.23+acc_sleep_dur_AD_mn.3gp+Family.history.cancer+start.time.of.wear90010.month+Chronotype, data = light.cancer.unimputed)
model3_summary <- summary(cox.daylightAverage.imputedPhot.FullAdjusted)
ExpCoef1_with_CI <- paste0(round(exp(model3_summary$coefficients[1, 1]), 3), " (", round(model3_summary$conf.int[1, 3], 3), " - ", round(model3_summary$conf.int[1, 4], 3), "), ", round(model3_summary$coefficients[1, 5], 3))
results <- rbind(results, data.frame(Model = "Model 3",Nevent = model3_summary$nevent,N = model3_summary$n,ExpCoef1 = ExpCoef1_with_CI))
rm(cox.daylightAverage.imputedPhot.FullAdjusted)
write.csv(results, "sensitivity-unimputed-daylightAverage.imputedPhot-Gastrointestinal.HDC.csv", row.names = FALSE)
#2gp-daylightAverage.imputedPhot
results <- data.frame(Model = character(0), Nevent = integer(0), N = integer(0), ExpCoef1 = character(0))
# Model 1
cox.daylightAverage.imputedPhot.FullAdjusted <- coxph(Surv(FUduration.acti.Gastrointestinal.Mortality.ICD10, Incidental.acti.Gastrointestinal.Mortality.ICD10) ~ daylightAverage.imputedPhot.2gp+age.acti+sex31, data = light.cancer.unimputed)
model1_summary <- summary(cox.daylightAverage.imputedPhot.FullAdjusted)
ExpCoef1_with_CI <- paste0(round(exp(model1_summary$coefficients[1, 1]), 3), " (", round(model1_summary$conf.int[1, 3], 3), " - ", round(model1_summary$conf.int[1, 4], 3), "), ", round(model1_summary$coefficients[1, 5], 3))
results <- rbind(results, data.frame(Model = "Model 1",Nevent = model1_summary$nevent,N = model1_summary$n,ExpCoef1 = ExpCoef1_with_CI))
rm(cox.daylightAverage.imputedPhot.FullAdjusted)
# Model 2
cox.daylightAverage.imputedPhot.FullAdjusted <- coxph(Surv(FUduration.acti.Gastrointestinal.Mortality.ICD10, Incidental.acti.Gastrointestinal.Mortality.ICD10) ~ daylightAverage.imputedPhot.2gp+age.acti+sex31+ethnic.white21000.2gp+townsend.deprivation.index189+assessment.centre54+Final_Education_FULL+Final_BMI_categories_FULL+Final_Healthy_diet_score_FULL+Final_Smoking_status_FULL+Final_Alcohol_frequency_categories_FULL+start.time.of.wear90010.month, data = light.cancer.unimputed)
model2_summary <- summary(cox.daylightAverage.imputedPhot.FullAdjusted)
ExpCoef1_with_CI <- paste0(round(exp(model2_summary$coefficients[1, 1]), 3), " (", round(model2_summary$conf.int[1, 3], 3), " - ", round(model2_summary$conf.int[1, 4], 3), "), ", round(model2_summary$coefficients[1, 5], 3))
results <- rbind(results, data.frame(Model = "Model 2",Nevent = model2_summary$nevent,N = model2_summary$n,ExpCoef1 = ExpCoef1_with_CI))
rm(cox.daylightAverage.imputedPhot.FullAdjusted)
# Model 3
cox.daylightAverage.imputedPhot.FullAdjusted <- coxph(Surv(FUduration.acti.Gastrointestinal.Mortality.ICD10, Incidental.acti.Gastrointestinal.Mortality.ICD10) ~ daylightAverage.imputedPhot.2gp+age.acti+sex31+ethnic.white21000.2gp+townsend.deprivation.index189+assessment.centre54+Final_Education_FULL+Final_BMI_categories_FULL+Final_Healthy_diet_score_FULL+Final_Smoking_status_FULL+Final_Alcohol_frequency_categories_FULL+photoperiod+MVPA1005M400.Weekly.0.23+acc_sleep_dur_AD_mn.3gp+Family.history.cancer+start.time.of.wear90010.month+Chronotype, data = light.cancer.unimputed)
model3_summary <- summary(cox.daylightAverage.imputedPhot.FullAdjusted)
ExpCoef1_with_CI <- paste0(round(exp(model3_summary$coefficients[1, 1]), 3), " (", round(model3_summary$conf.int[1, 3], 3), " - ", round(model3_summary$conf.int[1, 4], 3), "), ", round(model3_summary$coefficients[1, 5], 3))
results <- rbind(results, data.frame(Model = "Model 3",Nevent = model3_summary$nevent,N = model3_summary$n,ExpCoef1 = ExpCoef1_with_CI))
rm(cox.daylightAverage.imputedPhot.FullAdjusted)
write.csv(results, "sentivity-unimputed-daylightAverage.imputedPhot-Gastrointestinal.Mortality.csv", row.names = FALSE)

colnames(light.cancer.unimputed)
#2gp-daylightduration5000.imputedPhot---GI incidence

results <- data.frame(Model = character(0), Nevent = integer(0), N = integer(0), ExpCoef1 = character(0))
# Model 1
cox.daylightduration5000.imputedPhot.FullAdjusted <- coxph(Surv(FUduration.acti.Gastrointestinal.HDC.ICD10, Incidental.acti.Gastrointestinal.HDC.ICD10) ~ daylightduration5000.imputedPhot.2gp+age.acti+sex31, data = light.cancer.unimputed)
model1_summary <- summary(cox.daylightduration5000.imputedPhot.FullAdjusted)
ExpCoef1_with_CI <- paste0(round(exp(model1_summary$coefficients[1, 1]), 3), " (", round(model1_summary$conf.int[1, 3], 3), " - ", round(model1_summary$conf.int[1, 4], 3), "), ", round(model1_summary$coefficients[1, 5], 3))
results <- rbind(results, data.frame(Model = "Model 1",Nevent = model1_summary$nevent,N = model1_summary$n,ExpCoef1 = ExpCoef1_with_CI))
rm(cox.daylightduration5000.imputedPhot.FullAdjusted)
# Model 2
cox.daylightduration5000.imputedPhot.FullAdjusted <- coxph(Surv(FUduration.acti.Gastrointestinal.HDC.ICD10, Incidental.acti.Gastrointestinal.HDC.ICD10) ~ daylightduration5000.imputedPhot.2gp+age.acti+sex31+ethnic.white21000.2gp+townsend.deprivation.index189+assessment.centre54+Final_Education_FULL+Final_BMI_categories_FULL+Final_Healthy_diet_score_FULL+Final_Smoking_status_FULL+Final_Alcohol_frequency_categories_FULL+start.time.of.wear90010.month, data = light.cancer.unimputed)
model2_summary <- summary(cox.daylightduration5000.imputedPhot.FullAdjusted)
ExpCoef1_with_CI <- paste0(round(exp(model2_summary$coefficients[1, 1]), 3), " (", round(model2_summary$conf.int[1, 3], 3), " - ", round(model2_summary$conf.int[1, 4], 3), "), ", round(model2_summary$coefficients[1, 5], 3))
results <- rbind(results, data.frame(Model = "Model 2",Nevent = model2_summary$nevent,N = model2_summary$n,ExpCoef1 = ExpCoef1_with_CI))
rm(cox.daylightduration5000.imputedPhot.FullAdjusted)
# Model 3
cox.daylightduration5000.imputedPhot.FullAdjusted <- coxph(Surv(FUduration.acti.Gastrointestinal.HDC.ICD10, Incidental.acti.Gastrointestinal.HDC.ICD10) ~ daylightduration5000.imputedPhot.2gp+age.acti+sex31+ethnic.white21000.2gp+townsend.deprivation.index189+assessment.centre54+Final_Education_FULL+Final_BMI_categories_FULL+Final_Healthy_diet_score_FULL+Final_Smoking_status_FULL+Final_Alcohol_frequency_categories_FULL+photoperiod+MVPA1005M400.Weekly.0.23+acc_sleep_dur_AD_mn.3gp+Family.history.cancer+start.time.of.wear90010.month+Chronotype, data = light.cancer.unimputed)
model3_summary <- summary(cox.daylightduration5000.imputedPhot.FullAdjusted)
ExpCoef1_with_CI <- paste0(round(exp(model3_summary$coefficients[1, 1]), 3), " (", round(model3_summary$conf.int[1, 3], 3), " - ", round(model3_summary$conf.int[1, 4], 3), "), ", round(model3_summary$coefficients[1, 5], 3))
results <- rbind(results, data.frame(Model = "Model 3",Nevent = model3_summary$nevent,N = model3_summary$n,ExpCoef1 = ExpCoef1_with_CI))
rm(cox.daylightduration5000.imputedPhot.FullAdjusted)
write.csv(results, "sensitivity-unimputed-daylightduration5000.imputedPhot-Gastrointestinal.HDC.csv", row.names = FALSE)

#2gp-daylightduration5000.imputedPhot--------GI Mortality
results <- data.frame(Model = character(0), Nevent = integer(0), N = integer(0), ExpCoef1 = character(0))
# Model 1
cox.daylightduration5000.imputedPhot.FullAdjusted <- coxph(Surv(FUduration.acti.Gastrointestinal.Mortality.ICD10, Incidental.acti.Gastrointestinal.Mortality.ICD10) ~ daylightduration5000.imputedPhot.2gp+age.acti+sex31, data = light.cancer.unimputed)
model1_summary <- summary(cox.daylightduration5000.imputedPhot.FullAdjusted)
ExpCoef1_with_CI <- paste0(round(exp(model1_summary$coefficients[1, 1]), 3), " (", round(model1_summary$conf.int[1, 3], 3), " - ", round(model1_summary$conf.int[1, 4], 3), "), ", round(model1_summary$coefficients[1, 5], 3))
results <- rbind(results, data.frame(Model = "Model 1",Nevent = model1_summary$nevent,N = model1_summary$n,ExpCoef1 = ExpCoef1_with_CI))
rm(cox.daylightduration5000.imputedPhot.FullAdjusted)
# Model 2
cox.daylightduration5000.imputedPhot.FullAdjusted <- coxph(Surv(FUduration.acti.Gastrointestinal.Mortality.ICD10, Incidental.acti.Gastrointestinal.Mortality.ICD10) ~ daylightduration5000.imputedPhot.2gp+age.acti+sex31+ethnic.white21000.2gp+townsend.deprivation.index189+assessment.centre54+Final_Education_FULL+Final_BMI_categories_FULL+Final_Healthy_diet_score_FULL+Final_Smoking_status_FULL+Final_Alcohol_frequency_categories_FULL+start.time.of.wear90010.month, data = light.cancer.unimputed)
model2_summary <- summary(cox.daylightduration5000.imputedPhot.FullAdjusted)
ExpCoef1_with_CI <- paste0(round(exp(model2_summary$coefficients[1, 1]), 3), " (", round(model2_summary$conf.int[1, 3], 3), " - ", round(model2_summary$conf.int[1, 4], 3), "), ", round(model2_summary$coefficients[1, 5], 3))
results <- rbind(results, data.frame(Model = "Model 2",Nevent = model2_summary$nevent,N = model2_summary$n,ExpCoef1 = ExpCoef1_with_CI))
rm(cox.daylightduration5000.imputedPhot.FullAdjusted)
# Model 3
cox.daylightduration5000.imputedPhot.FullAdjusted <- coxph(Surv(FUduration.acti.Gastrointestinal.Mortality.ICD10, Incidental.acti.Gastrointestinal.Mortality.ICD10) ~ daylightduration5000.imputedPhot.2gp+age.acti+sex31+ethnic.white21000.2gp+townsend.deprivation.index189+assessment.centre54+Final_Education_FULL+Final_BMI_categories_FULL+Final_Healthy_diet_score_FULL+Final_Smoking_status_FULL+Final_Alcohol_frequency_categories_FULL+photoperiod+MVPA1005M400.Weekly.0.23+acc_sleep_dur_AD_mn.3gp+Family.history.cancer+start.time.of.wear90010.month+Chronotype, data = light.cancer.unimputed)
model3_summary <- summary(cox.daylightduration5000.imputedPhot.FullAdjusted)
ExpCoef1_with_CI <- paste0(round(exp(model3_summary$coefficients[1, 1]), 3), " (", round(model3_summary$conf.int[1, 3], 3), " - ", round(model3_summary$conf.int[1, 4], 3), "), ", round(model3_summary$coefficients[1, 5], 3))
results <- rbind(results, data.frame(Model = "Model 3",Nevent = model3_summary$nevent,N = model3_summary$n,ExpCoef1 = ExpCoef1_with_CI))
rm(cox.daylightduration5000.imputedPhot.FullAdjusted)
write.csv(results, "sentivity-unimputed-daylightduration5000.imputedPhot-Gastrointestinal.Mortality.csv", row.names = FALSE)


#2.sensitivity analysis-excluding participants who reported doing shift work 
#2gp-daylightAverage.imputedPhot------GI incidence
results <- data.frame(Model = character(0), Nevent = integer(0), N = integer(0), ExpCoef1 = character(0))
# Model 1
cox.daylightAverage.imputedPhot.FullAdjusted <- coxph(Surv(FUduration.acti.Pancreas.HDC.ICD10, Incidental.acti.Pancreas.HDC.ICD10) ~ daylightAverage.imputedPhot.2gp+age.acti+sex31, data = light.cancer110[!(light.cancer110$SW_history == 1),])
model1_summary <- summary(cox.daylightAverage.imputedPhot.FullAdjusted)
ExpCoef1_with_CI <- paste0(round(exp(model1_summary$coefficients[1, 1]), 3), " (", round(model1_summary$conf.int[1, 3], 3), " - ", round(model1_summary$conf.int[1, 4], 3), "), ", round(model1_summary$coefficients[1, 5], 3))
results <- rbind(results, data.frame(Model = "Model 1",Nevent = model1_summary$nevent,N = model1_summary$n,ExpCoef1 = ExpCoef1_with_CI))
rm(cox.daylightAverage.imputedPhot.FullAdjusted)
# Model 2
cox.daylightAverage.imputedPhot.FullAdjusted <- coxph(Surv(FUduration.acti.Pancreas.HDC.ICD10, Incidental.acti.Pancreas.HDC.ICD10) ~ daylightAverage.imputedPhot.2gp+age.acti+sex31+ethnic.white21000.2gp+townsend.deprivation.index189+assessment.centre54+Final_Education_FULL+Final_BMI_categories_FULL+Final_Healthy_diet_score_FULL+Final_Smoking_status_FULL+Final_Alcohol_frequency_categories_FULL+start.time.of.wear90010.month, data = light.cancer110[!(light.cancer110$SW_history == 1),])
model2_summary <- summary(cox.daylightAverage.imputedPhot.FullAdjusted)
ExpCoef1_with_CI <- paste0(round(exp(model2_summary$coefficients[1, 1]), 3), " (", round(model2_summary$conf.int[1, 3], 3), " - ", round(model2_summary$conf.int[1, 4], 3), "), ", round(model2_summary$coefficients[1, 5], 3))
results <- rbind(results, data.frame(Model = "Model 2",Nevent = model2_summary$nevent,N = model2_summary$n,ExpCoef1 = ExpCoef1_with_CI))
rm(cox.daylightAverage.imputedPhot.FullAdjusted)
# Model 3
cox.daylightAverage.imputedPhot.FullAdjusted <- coxph(Surv(FUduration.acti.Pancreas.HDC.ICD10, Incidental.acti.Pancreas.HDC.ICD10) ~ daylightAverage.imputedPhot.2gp+age.acti+sex31+ethnic.white21000.2gp+townsend.deprivation.index189+assessment.centre54+Final_Education_FULL+Final_BMI_categories_FULL+Final_Healthy_diet_score_FULL+Final_Smoking_status_FULL+Final_Alcohol_frequency_categories_FULL+photoperiod+MVPA1005M400.Weekly.0.23+acc_sleep_dur_AD_mn.3gp+Family.history.cancer+start.time.of.wear90010.month+Chronotype, data = light.cancer110[!(light.cancer110$SW_history == 1),])
model3_summary <- summary(cox.daylightAverage.imputedPhot.FullAdjusted)
ExpCoef1_with_CI <- paste0(round(exp(model3_summary$coefficients[1, 1]), 3), " (", round(model3_summary$conf.int[1, 3], 3), " - ", round(model3_summary$conf.int[1, 4], 3), "), ", round(model3_summary$coefficients[1, 5], 3))
results <- rbind(results, data.frame(Model = "Model 3",Nevent = model3_summary$nevent,N = model3_summary$n,ExpCoef1 = ExpCoef1_with_CI))
rm(cox.daylightAverage.imputedPhot.FullAdjusted)
write.csv(results, "sentivity-SW-daylightAverage.imputedPhot-Pancreas.HDC.csv", row.names = FALSE)

#2gp-daylightAverage.imputedPhot------Pancreas Mortality
results <- data.frame(Model = character(0), Nevent = integer(0), N = integer(0), ExpCoef1 = character(0))
# Model 1
cox.daylightAverage.imputedPhot.FullAdjusted <- coxph(Surv(FUduration.acti.Pancreas.Mortality.ICD10, Incidental.acti.Pancreas.Mortality.ICD10) ~ daylightAverage.imputedPhot.2gp+age.acti+sex31, data = light.cancer110[!(light.cancer110$SW_history == 1),])
model1_summary <- summary(cox.daylightAverage.imputedPhot.FullAdjusted)
ExpCoef1_with_CI <- paste0(round(exp(model1_summary$coefficients[1, 1]), 3), " (", round(model1_summary$conf.int[1, 3], 3), " - ", round(model1_summary$conf.int[1, 4], 3), "), ", round(model1_summary$coefficients[1, 5], 3))
results <- rbind(results, data.frame(Model = "Model 1",Nevent = model1_summary$nevent,N = model1_summary$n,ExpCoef1 = ExpCoef1_with_CI))
rm(cox.daylightAverage.imputedPhot.FullAdjusted)
# Model 2
cox.daylightAverage.imputedPhot.FullAdjusted <- coxph(Surv(FUduration.acti.Pancreas.Mortality.ICD10, Incidental.acti.Pancreas.Mortality.ICD10) ~ daylightAverage.imputedPhot.2gp+age.acti+sex31+ethnic.white21000.2gp+townsend.deprivation.index189+assessment.centre54+Final_Education_FULL+Final_BMI_categories_FULL+Final_Healthy_diet_score_FULL+Final_Smoking_status_FULL+Final_Alcohol_frequency_categories_FULL+start.time.of.wear90010.month, data = light.cancer110[!(light.cancer110$SW_history == 1),])
model2_summary <- summary(cox.daylightAverage.imputedPhot.FullAdjusted)
ExpCoef1_with_CI <- paste0(round(exp(model2_summary$coefficients[1, 1]), 3), " (", round(model2_summary$conf.int[1, 3], 3), " - ", round(model2_summary$conf.int[1, 4], 3), "), ", round(model2_summary$coefficients[1, 5], 3))
results <- rbind(results, data.frame(Model = "Model 2",Nevent = model2_summary$nevent,N = model2_summary$n,ExpCoef1 = ExpCoef1_with_CI))
rm(cox.daylightAverage.imputedPhot.FullAdjusted)
# Model 3
cox.daylightAverage.imputedPhot.FullAdjusted <- coxph(Surv(FUduration.acti.Pancreas.Mortality.ICD10, Incidental.acti.Pancreas.Mortality.ICD10) ~ daylightAverage.imputedPhot.2gp+age.acti+sex31+ethnic.white21000.2gp+townsend.deprivation.index189+assessment.centre54+Final_Education_FULL+Final_BMI_categories_FULL+Final_Healthy_diet_score_FULL+Final_Smoking_status_FULL+Final_Alcohol_frequency_categories_FULL+photoperiod+MVPA1005M400.Weekly.0.23+acc_sleep_dur_AD_mn.3gp+Family.history.cancer+start.time.of.wear90010.month+Chronotype, data = light.cancer110[!(light.cancer110$SW_history == 1),])
model3_summary <- summary(cox.daylightAverage.imputedPhot.FullAdjusted)
ExpCoef1_with_CI <- paste0(round(exp(model3_summary$coefficients[1, 1]), 3), " (", round(model3_summary$conf.int[1, 3], 3), " - ", round(model3_summary$conf.int[1, 4], 3), "), ", round(model3_summary$coefficients[1, 5], 3))
results <- rbind(results, data.frame(Model = "Model 3",Nevent = model3_summary$nevent,N = model3_summary$n,ExpCoef1 = ExpCoef1_with_CI))
rm(cox.daylightAverage.imputedPhot.FullAdjusted)
write.csv(results, "sentivity-SW-daylightAverage.imputedPhot-Pancreas.Mortality.csv", row.names = FALSE)

#2gp-daylightduration5000.imputedPhot------GI incidence
results <- data.frame(Model = character(0), Nevent = integer(0), N = integer(0), ExpCoef1 = character(0))
# Model 1
cox.daylightduration5000.imputedPhot.FullAdjusted <- coxph(Surv(FUduration.acti.Pancreas.HDC.ICD10, Incidental.acti.Pancreas.HDC.ICD10) ~ daylightduration5000.imputedPhot.2gp+age.acti+sex31, data = light.cancer110[!(light.cancer110$SW_history == 1),])
model1_summary <- summary(cox.daylightduration5000.imputedPhot.FullAdjusted)
ExpCoef1_with_CI <- paste0(round(exp(model1_summary$coefficients[1, 1]), 3), " (", round(model1_summary$conf.int[1, 3], 3), " - ", round(model1_summary$conf.int[1, 4], 3), "), ", round(model1_summary$coefficients[1, 5], 3))
results <- rbind(results, data.frame(Model = "Model 1",Nevent = model1_summary$nevent,N = model1_summary$n,ExpCoef1 = ExpCoef1_with_CI))
rm(cox.daylightduration5000.imputedPhot.FullAdjusted)
# Model 2
cox.daylightduration5000.imputedPhot.FullAdjusted <- coxph(Surv(FUduration.acti.Pancreas.HDC.ICD10, Incidental.acti.Pancreas.HDC.ICD10) ~ daylightduration5000.imputedPhot.2gp+age.acti+sex31+ethnic.white21000.2gp+townsend.deprivation.index189+assessment.centre54+Final_Education_FULL+Final_BMI_categories_FULL+Final_Healthy_diet_score_FULL+Final_Smoking_status_FULL+Final_Alcohol_frequency_categories_FULL+start.time.of.wear90010.month, data = light.cancer110[!(light.cancer110$SW_history == 1),])
model2_summary <- summary(cox.daylightduration5000.imputedPhot.FullAdjusted)
ExpCoef1_with_CI <- paste0(round(exp(model2_summary$coefficients[1, 1]), 3), " (", round(model2_summary$conf.int[1, 3], 3), " - ", round(model2_summary$conf.int[1, 4], 3), "), ", round(model2_summary$coefficients[1, 5], 3))
results <- rbind(results, data.frame(Model = "Model 2",Nevent = model2_summary$nevent,N = model2_summary$n,ExpCoef1 = ExpCoef1_with_CI))
rm(cox.daylightduration5000.imputedPhot.FullAdjusted)
# Model 3
cox.daylightduration5000.imputedPhot.FullAdjusted <- coxph(Surv(FUduration.acti.Pancreas.HDC.ICD10, Incidental.acti.Pancreas.HDC.ICD10) ~ daylightduration5000.imputedPhot.2gp+age.acti+sex31+ethnic.white21000.2gp+townsend.deprivation.index189+assessment.centre54+Final_Education_FULL+Final_BMI_categories_FULL+Final_Healthy_diet_score_FULL+Final_Smoking_status_FULL+Final_Alcohol_frequency_categories_FULL+photoperiod+MVPA1005M400.Weekly.0.23+acc_sleep_dur_AD_mn.3gp+Family.history.cancer+start.time.of.wear90010.month+Chronotype, data = light.cancer110[!(light.cancer110$SW_history == 1),])
model3_summary <- summary(cox.daylightduration5000.imputedPhot.FullAdjusted)
ExpCoef1_with_CI <- paste0(round(exp(model3_summary$coefficients[1, 1]), 3), " (", round(model3_summary$conf.int[1, 3], 3), " - ", round(model3_summary$conf.int[1, 4], 3), "), ", round(model3_summary$coefficients[1, 5], 3))
results <- rbind(results, data.frame(Model = "Model 3",Nevent = model3_summary$nevent,N = model3_summary$n,ExpCoef1 = ExpCoef1_with_CI))
rm(cox.daylightduration5000.imputedPhot.FullAdjusted)
write.csv(results, "sentivity-SW-daylightduration5000.imputedPhot-Pancreas.HDC.csv", row.names = FALSE)

#2gp-daylightduration5000.imputedPhot------GI Mortality
results <- data.frame(Model = character(0), Nevent = integer(0), N = integer(0), ExpCoef1 = character(0))
# Model 1
cox.daylightduration5000.imputedPhot.FullAdjusted <- coxph(Surv(FUduration.acti.Pancreas.Mortality.ICD10, Incidental.acti.Pancreas.Mortality.ICD10) ~ daylightduration5000.imputedPhot.2gp+age.acti+sex31, data = light.cancer110[!(light.cancer110$SW_history == 1),])
model1_summary <- summary(cox.daylightduration5000.imputedPhot.FullAdjusted)
ExpCoef1_with_CI <- paste0(round(exp(model1_summary$coefficients[1, 1]), 3), " (", round(model1_summary$conf.int[1, 3], 3), " - ", round(model1_summary$conf.int[1, 4], 3), "), ", round(model1_summary$coefficients[1, 5], 3))
results <- rbind(results, data.frame(Model = "Model 1",Nevent = model1_summary$nevent,N = model1_summary$n,ExpCoef1 = ExpCoef1_with_CI))
rm(cox.daylightduration5000.imputedPhot.FullAdjusted)
# Model 2
cox.daylightduration5000.imputedPhot.FullAdjusted <- coxph(Surv(FUduration.acti.Pancreas.Mortality.ICD10, Incidental.acti.Pancreas.Mortality.ICD10) ~ daylightduration5000.imputedPhot.2gp+age.acti+sex31+ethnic.white21000.2gp+townsend.deprivation.index189+assessment.centre54+Final_Education_FULL+Final_BMI_categories_FULL+Final_Healthy_diet_score_FULL+Final_Smoking_status_FULL+Final_Alcohol_frequency_categories_FULL+start.time.of.wear90010.month, data = light.cancer110[!(light.cancer110$SW_history == 1),])
model2_summary <- summary(cox.daylightduration5000.imputedPhot.FullAdjusted)
ExpCoef1_with_CI <- paste0(round(exp(model2_summary$coefficients[1, 1]), 3), " (", round(model2_summary$conf.int[1, 3], 3), " - ", round(model2_summary$conf.int[1, 4], 3), "), ", round(model2_summary$coefficients[1, 5], 3))
results <- rbind(results, data.frame(Model = "Model 2",Nevent = model2_summary$nevent,N = model2_summary$n,ExpCoef1 = ExpCoef1_with_CI))
rm(cox.daylightduration5000.imputedPhot.FullAdjusted)
# Model 3
cox.daylightduration5000.imputedPhot.FullAdjusted <- coxph(Surv(FUduration.acti.Pancreas.Mortality.ICD10, Incidental.acti.Pancreas.Mortality.ICD10) ~ daylightduration5000.imputedPhot.2gp+age.acti+sex31+ethnic.white21000.2gp+townsend.deprivation.index189+assessment.centre54+Final_Education_FULL+Final_BMI_categories_FULL+Final_Healthy_diet_score_FULL+Final_Smoking_status_FULL+Final_Alcohol_frequency_categories_FULL+photoperiod+MVPA1005M400.Weekly.0.23+acc_sleep_dur_AD_mn.3gp+Family.history.cancer+start.time.of.wear90010.month+Chronotype, data = light.cancer110[!(light.cancer110$SW_history == 1),])
model3_summary <- summary(cox.daylightduration5000.imputedPhot.FullAdjusted)
ExpCoef1_with_CI <- paste0(round(exp(model3_summary$coefficients[1, 1]), 3), " (", round(model3_summary$conf.int[1, 3], 3), " - ", round(model3_summary$conf.int[1, 4], 3), "), ", round(model3_summary$coefficients[1, 5], 3))
results <- rbind(results, data.frame(Model = "Model 3",Nevent = model3_summary$nevent,N = model3_summary$n,ExpCoef1 = ExpCoef1_with_CI))
rm(cox.daylightduration5000.imputedPhot.FullAdjusted)
write.csv(results, "sentivity-SW-daylightduration5000.imputedPhot-Pancreas.Mortality.csv", row.names = FALSE)


#3.sensitivity analysis-excluding participans wearing antigraphy less than 6 days
colnames(light.cancer110)
HDC.df34.covariates1469$wear.duration.overall90051
frq(HDC.df34.covariates1469$wear.duration.overall90051)
wearduration<-HDC.df34.covariates1469[,c('eid',
                                           'wear.duration.overall90051')]
light.cancer110<-merge(light.cancer110,wearduration, by ="eid", all.x = TRUE)
light.cancer110<-light.cancer225
#2gp-daylightAverage.imputedPhot------GI incidence
results <- data.frame(Model = character(0), Nevent = integer(0), N = integer(0), ExpCoef1 = character(0))
# Model 1
cox.daylightAverage.imputedPhot.FullAdjusted <- coxph(Surv(FUduration.acti.Pancreas.HDC.ICD10, Incidental.acti.Pancreas.HDC.ICD10) ~ daylightAverage.imputedPhot.2gp+age.acti+sex31, data = light.cancer110[(light.cancer110$wear.duration.overall90051>=6),])
model1_summary <- summary(cox.daylightAverage.imputedPhot.FullAdjusted)
ExpCoef1_with_CI <- paste0(round(exp(model1_summary$coefficients[1, 1]), 3), " (", round(model1_summary$conf.int[1, 3], 3), " - ", round(model1_summary$conf.int[1, 4], 3), "), ", round(model1_summary$coefficients[1, 5], 3))
results <- rbind(results, data.frame(Model = "Model 1",Nevent = model1_summary$nevent,N = model1_summary$n,ExpCoef1 = ExpCoef1_with_CI))
rm(cox.daylightAverage.imputedPhot.FullAdjusted)
# Model 2
cox.daylightAverage.imputedPhot.FullAdjusted <- coxph(Surv(FUduration.acti.Pancreas.HDC.ICD10, Incidental.acti.Pancreas.HDC.ICD10) ~ daylightAverage.imputedPhot.2gp+age.acti+sex31+ethnic.white21000.2gp+townsend.deprivation.index189+assessment.centre54+Final_Education_FULL+Final_BMI_categories_FULL+Final_Healthy_diet_score_FULL+Final_Smoking_status_FULL+Final_Alcohol_frequency_categories_FULL+start.time.of.wear90010.month, data = light.cancer110[(light.cancer110$wear.duration.overall90051>=6),])
model2_summary <- summary(cox.daylightAverage.imputedPhot.FullAdjusted)
ExpCoef1_with_CI <- paste0(round(exp(model2_summary$coefficients[1, 1]), 3), " (", round(model2_summary$conf.int[1, 3], 3), " - ", round(model2_summary$conf.int[1, 4], 3), "), ", round(model2_summary$coefficients[1, 5], 3))
results <- rbind(results, data.frame(Model = "Model 2",Nevent = model2_summary$nevent,N = model2_summary$n,ExpCoef1 = ExpCoef1_with_CI))
rm(cox.daylightAverage.imputedPhot.FullAdjusted)
# Model 3
cox.daylightAverage.imputedPhot.FullAdjusted <- coxph(Surv(FUduration.acti.Pancreas.HDC.ICD10, Incidental.acti.Pancreas.HDC.ICD10) ~ daylightAverage.imputedPhot.2gp+age.acti+sex31+ethnic.white21000.2gp+townsend.deprivation.index189+assessment.centre54+Final_Education_FULL+Final_BMI_categories_FULL+Final_Healthy_diet_score_FULL+Final_Smoking_status_FULL+Final_Alcohol_frequency_categories_FULL+photoperiod+MVPA1005M400.Weekly.0.23+acc_sleep_dur_AD_mn.3gp+Family.history.cancer+start.time.of.wear90010.month+Chronotype, data = light.cancer110[(light.cancer110$wear.duration.overall90051>=6),])
model3_summary <- summary(cox.daylightAverage.imputedPhot.FullAdjusted)
ExpCoef1_with_CI <- paste0(round(exp(model3_summary$coefficients[1, 1]), 3), " (", round(model3_summary$conf.int[1, 3], 3), " - ", round(model3_summary$conf.int[1, 4], 3), "), ", round(model3_summary$coefficients[1, 5], 3))
results <- rbind(results, data.frame(Model = "Model 3",Nevent = model3_summary$nevent,N = model3_summary$n,ExpCoef1 = ExpCoef1_with_CI))
rm(cox.daylightAverage.imputedPhot.FullAdjusted)
write.csv(results, "sentivity-weartime-daylightAverage.imputedPhot-Pancreas.HDC.csv", row.names = FALSE)

#2gp-daylightAverage.imputedPhot------Pancreas Mortality
results <- data.frame(Model = character(0), Nevent = integer(0), N = integer(0), ExpCoef1 = character(0))
# Model 1
cox.daylightAverage.imputedPhot.FullAdjusted <- coxph(Surv(FUduration.acti.Pancreas.Mortality.ICD10, Incidental.acti.Pancreas.Mortality.ICD10) ~ daylightAverage.imputedPhot.2gp+age.acti+sex31, data = light.cancer110[(light.cancer110$wear.duration.overall90051>=6),])
model1_summary <- summary(cox.daylightAverage.imputedPhot.FullAdjusted)
ExpCoef1_with_CI <- paste0(round(exp(model1_summary$coefficients[1, 1]), 3), " (", round(model1_summary$conf.int[1, 3], 3), " - ", round(model1_summary$conf.int[1, 4], 3), "), ", round(model1_summary$coefficients[1, 5], 3))
results <- rbind(results, data.frame(Model = "Model 1",Nevent = model1_summary$nevent,N = model1_summary$n,ExpCoef1 = ExpCoef1_with_CI))
rm(cox.daylightAverage.imputedPhot.FullAdjusted)
# Model 2
cox.daylightAverage.imputedPhot.FullAdjusted <- coxph(Surv(FUduration.acti.Pancreas.Mortality.ICD10, Incidental.acti.Pancreas.Mortality.ICD10) ~ daylightAverage.imputedPhot.2gp+age.acti+sex31+ethnic.white21000.2gp+townsend.deprivation.index189+assessment.centre54+Final_Education_FULL+Final_BMI_categories_FULL+Final_Healthy_diet_score_FULL+Final_Smoking_status_FULL+Final_Alcohol_frequency_categories_FULL+start.time.of.wear90010.month, data = light.cancer110[(light.cancer110$wear.duration.overall90051>=6),])
model2_summary <- summary(cox.daylightAverage.imputedPhot.FullAdjusted)
ExpCoef1_with_CI <- paste0(round(exp(model2_summary$coefficients[1, 1]), 3), " (", round(model2_summary$conf.int[1, 3], 3), " - ", round(model2_summary$conf.int[1, 4], 3), "), ", round(model2_summary$coefficients[1, 5], 3))
results <- rbind(results, data.frame(Model = "Model 2",Nevent = model2_summary$nevent,N = model2_summary$n,ExpCoef1 = ExpCoef1_with_CI))
rm(cox.daylightAverage.imputedPhot.FullAdjusted)
# Model 3
cox.daylightAverage.imputedPhot.FullAdjusted <- coxph(Surv(FUduration.acti.Pancreas.Mortality.ICD10, Incidental.acti.Pancreas.Mortality.ICD10) ~ daylightAverage.imputedPhot.2gp+age.acti+sex31+ethnic.white21000.2gp+townsend.deprivation.index189+assessment.centre54+Final_Education_FULL+Final_BMI_categories_FULL+Final_Healthy_diet_score_FULL+Final_Smoking_status_FULL+Final_Alcohol_frequency_categories_FULL+photoperiod+MVPA1005M400.Weekly.0.23+acc_sleep_dur_AD_mn.3gp+Family.history.cancer+start.time.of.wear90010.month+Chronotype, data = light.cancer110[(light.cancer110$wear.duration.overall90051>=6),])
model3_summary <- summary(cox.daylightAverage.imputedPhot.FullAdjusted)
ExpCoef1_with_CI <- paste0(round(exp(model3_summary$coefficients[1, 1]), 3), " (", round(model3_summary$conf.int[1, 3], 3), " - ", round(model3_summary$conf.int[1, 4], 3), "), ", round(model3_summary$coefficients[1, 5], 3))
results <- rbind(results, data.frame(Model = "Model 3",Nevent = model3_summary$nevent,N = model3_summary$n,ExpCoef1 = ExpCoef1_with_CI))
rm(cox.daylightAverage.imputedPhot.FullAdjusted)
write.csv(results, "sentivity-weartime-daylightAverage.imputedPhot-Pancreas.Mortality.csv", row.names = FALSE)

#2gp-daylightduration5000.imputedPhot------Pancreas incidence
results <- data.frame(Model = character(0), Nevent = integer(0), N = integer(0), ExpCoef1 = character(0))
# Model 1
cox.daylightduration5000.imputedPhot.FullAdjusted <- coxph(Surv(FUduration.acti.Pancreas.HDC.ICD10, Incidental.acti.Pancreas.HDC.ICD10) ~ daylightduration5000.imputedPhot.2gp+age.acti+sex31, data = light.cancer110[(light.cancer110$wear.duration.overall90051>=6),])
model1_summary <- summary(cox.daylightduration5000.imputedPhot.FullAdjusted)
ExpCoef1_with_CI <- paste0(round(exp(model1_summary$coefficients[1, 1]), 3), " (", round(model1_summary$conf.int[1, 3], 3), " - ", round(model1_summary$conf.int[1, 4], 3), "), ", round(model1_summary$coefficients[1, 5], 3))
results <- rbind(results, data.frame(Model = "Model 1",Nevent = model1_summary$nevent,N = model1_summary$n,ExpCoef1 = ExpCoef1_with_CI))
rm(cox.daylightduration5000.imputedPhot.FullAdjusted)
# Model 2
cox.daylightduration5000.imputedPhot.FullAdjusted <- coxph(Surv(FUduration.acti.Pancreas.HDC.ICD10, Incidental.acti.Pancreas.HDC.ICD10) ~ daylightduration5000.imputedPhot.2gp+age.acti+sex31+ethnic.white21000.2gp+townsend.deprivation.index189+assessment.centre54+Final_Education_FULL+Final_BMI_categories_FULL+Final_Healthy_diet_score_FULL+Final_Smoking_status_FULL+Final_Alcohol_frequency_categories_FULL+start.time.of.wear90010.month, data = light.cancer110[(light.cancer110$wear.duration.overall90051>=6),])
model2_summary <- summary(cox.daylightduration5000.imputedPhot.FullAdjusted)
ExpCoef1_with_CI <- paste0(round(exp(model2_summary$coefficients[1, 1]), 3), " (", round(model2_summary$conf.int[1, 3], 3), " - ", round(model2_summary$conf.int[1, 4], 3), "), ", round(model2_summary$coefficients[1, 5], 3))
results <- rbind(results, data.frame(Model = "Model 2",Nevent = model2_summary$nevent,N = model2_summary$n,ExpCoef1 = ExpCoef1_with_CI))
rm(cox.daylightduration5000.imputedPhot.FullAdjusted)
# Model 3
cox.daylightduration5000.imputedPhot.FullAdjusted <- coxph(Surv(FUduration.acti.Pancreas.HDC.ICD10, Incidental.acti.Pancreas.HDC.ICD10) ~ daylightduration5000.imputedPhot.2gp+age.acti+sex31+ethnic.white21000.2gp+townsend.deprivation.index189+assessment.centre54+Final_Education_FULL+Final_BMI_categories_FULL+Final_Healthy_diet_score_FULL+Final_Smoking_status_FULL+Final_Alcohol_frequency_categories_FULL+photoperiod+MVPA1005M400.Weekly.0.23+acc_sleep_dur_AD_mn.3gp+Family.history.cancer+start.time.of.wear90010.month+Chronotype, data = light.cancer110[(light.cancer110$wear.duration.overall90051>=6),])
model3_summary <- summary(cox.daylightduration5000.imputedPhot.FullAdjusted)
ExpCoef1_with_CI <- paste0(round(exp(model3_summary$coefficients[1, 1]), 3), " (", round(model3_summary$conf.int[1, 3], 3), " - ", round(model3_summary$conf.int[1, 4], 3), "), ", round(model3_summary$coefficients[1, 5], 3))
results <- rbind(results, data.frame(Model = "Model 3",Nevent = model3_summary$nevent,N = model3_summary$n,ExpCoef1 = ExpCoef1_with_CI))
rm(cox.daylightduration5000.imputedPhot.FullAdjusted)
write.csv(results, "sentivity-weartime-daylightduration5000.imputedPhot-Pancreas.HDC.csv", row.names = FALSE)

#2gp-daylightduration5000.imputedPhot------Pancreas Mortality
results <- data.frame(Model = character(0), Nevent = integer(0), N = integer(0), ExpCoef1 = character(0))
# Model 1
cox.daylightduration5000.imputedPhot.FullAdjusted <- coxph(Surv(FUduration.acti.Pancreas.Mortality.ICD10, Incidental.acti.Pancreas.Mortality.ICD10) ~ daylightduration5000.imputedPhot.2gp+age.acti+sex31, data = light.cancer110[(light.cancer110$wear.duration.overall90051>=6),])
model1_summary <- summary(cox.daylightduration5000.imputedPhot.FullAdjusted)
ExpCoef1_with_CI <- paste0(round(exp(model1_summary$coefficients[1, 1]), 3), " (", round(model1_summary$conf.int[1, 3], 3), " - ", round(model1_summary$conf.int[1, 4], 3), "), ", round(model1_summary$coefficients[1, 5], 3))
results <- rbind(results, data.frame(Model = "Model 1",Nevent = model1_summary$nevent,N = model1_summary$n,ExpCoef1 = ExpCoef1_with_CI))
rm(cox.daylightduration5000.imputedPhot.FullAdjusted)
# Model 2
cox.daylightduration5000.imputedPhot.FullAdjusted <- coxph(Surv(FUduration.acti.Pancreas.Mortality.ICD10, Incidental.acti.Pancreas.Mortality.ICD10) ~ daylightduration5000.imputedPhot.2gp+age.acti+sex31+ethnic.white21000.2gp+townsend.deprivation.index189+assessment.centre54+Final_Education_FULL+Final_BMI_categories_FULL+Final_Healthy_diet_score_FULL+Final_Smoking_status_FULL+Final_Alcohol_frequency_categories_FULL+start.time.of.wear90010.month, data = light.cancer110[(light.cancer110$wear.duration.overall90051>=6),])
model2_summary <- summary(cox.daylightduration5000.imputedPhot.FullAdjusted)
ExpCoef1_with_CI <- paste0(round(exp(model2_summary$coefficients[1, 1]), 3), " (", round(model2_summary$conf.int[1, 3], 3), " - ", round(model2_summary$conf.int[1, 4], 3), "), ", round(model2_summary$coefficients[1, 5], 3))
results <- rbind(results, data.frame(Model = "Model 2",Nevent = model2_summary$nevent,N = model2_summary$n,ExpCoef1 = ExpCoef1_with_CI))
rm(cox.daylightduration5000.imputedPhot.FullAdjusted)
# Model 3
cox.daylightduration5000.imputedPhot.FullAdjusted <- coxph(Surv(FUduration.acti.Pancreas.Mortality.ICD10, Incidental.acti.Pancreas.Mortality.ICD10) ~ daylightduration5000.imputedPhot.2gp+age.acti+sex31+ethnic.white21000.2gp+townsend.deprivation.index189+assessment.centre54+Final_Education_FULL+Final_BMI_categories_FULL+Final_Healthy_diet_score_FULL+Final_Smoking_status_FULL+Final_Alcohol_frequency_categories_FULL+photoperiod+MVPA1005M400.Weekly.0.23+acc_sleep_dur_AD_mn.3gp+Family.history.cancer+start.time.of.wear90010.month+Chronotype, data = light.cancer110[(light.cancer110$wear.duration.overall90051>=6),])
model3_summary <- summary(cox.daylightduration5000.imputedPhot.FullAdjusted)
ExpCoef1_with_CI <- paste0(round(exp(model3_summary$coefficients[1, 1]), 3), " (", round(model3_summary$conf.int[1, 3], 3), " - ", round(model3_summary$conf.int[1, 4], 3), "), ", round(model3_summary$coefficients[1, 5], 3))
results <- rbind(results, data.frame(Model = "Model 3",Nevent = model3_summary$nevent,N = model3_summary$n,ExpCoef1 = ExpCoef1_with_CI))
rm(cox.daylightduration5000.imputedPhot.FullAdjusted)
write.csv(results, "sentivity-weartime-daylightduration5000.imputedPhot-Pancreas.Mortality.csv", row.names = FALSE)

#4.sensitivity analysis-excluding participans with relevant disorders, including gastroesophageal reflux disease, gastric ulcer, Gastric Duodenal ulcer, Duodenal ulcer,Gastritis and duodenitis, Acute appendicitis,Irritable bowel syndrome and non-alcoholic fatty liver disease
#2gp-daylightAverage.imputedPhot---GI  incidence
results <- data.frame(Model = character(0), Nevent = integer(0), N = integer(0), ExpCoef1 = character(0))
# Model 1
cox.daylightAverage.imputedPhot.FullAdjusted <- coxph(Surv(FUduration.acti.Gastrointestinal.HDC.ICD10, Incidental.acti.Gastrointestinal.HDC.ICD10) ~ daylightAverage.imputedPhot.2gp+age.acti+sex31, data=light.cancer110[!(light.cancer110$Incidental.acti.GastroOesophagealReflux.HDC.ICD10==1|light.cancer110$Incidental.acti.GastricDuodenalUlcer.HDC.ICD10==1|light.cancer110$Incidental.acti.GastricUlcer.HDC.ICD10==1| light.cancer110$Incidental.acti.DuodenalUlcer.HDC.ICD10==1|light.cancer110$Incidental.acti.GastritisDuodenitis.HDC.ICD10==1|light.cancer110$Incidental.acti.AcuteAppendicitis.HDC.ICD10==1|light.cancer110$Incidental.acti.IrritableBowelSyndrome.HDC.ICD10==1|light.cancer110$Incidental.acti.Cholelithiasis.HDC.ICD10==1|light.cancer110$Incidental.acti.NAFLD.HDC.ICD10==1),])
model1_summary <- summary(cox.daylightAverage.imputedPhot.FullAdjusted)
ExpCoef1_with_CI <- paste0(round(exp(model1_summary$coefficients[1, 1]), 3), " (", round(model1_summary$conf.int[1, 3], 3), " - ", round(model1_summary$conf.int[1, 4], 3), "), ", round(model1_summary$coefficients[1, 5], 3))
results <- rbind(results, data.frame(Model = "Model 1",Nevent = model1_summary$nevent,N = model1_summary$n,ExpCoef1 = ExpCoef1_with_CI))
rm(cox.daylightAverage.imputedPhot.FullAdjusted)
# Model 2
cox.daylightAverage.imputedPhot.FullAdjusted <- coxph(Surv(FUduration.acti.Gastrointestinal.HDC.ICD10, Incidental.acti.Gastrointestinal.HDC.ICD10) ~ daylightAverage.imputedPhot.2gp+age.acti+sex31+ethnic.white21000.2gp+townsend.deprivation.index189+assessment.centre54+Final_Education_FULL+Final_BMI_categories_FULL+Final_Healthy_diet_score_FULL+Final_Smoking_status_FULL+Final_Alcohol_frequency_categories_FULL+start.time.of.wear90010.month, data=light.cancer110[!(light.cancer110$Incidental.acti.GastroOesophagealReflux.HDC.ICD10==1|light.cancer110$Incidental.acti.GastricDuodenalUlcer.HDC.ICD10==1|light.cancer110$Incidental.acti.GastricUlcer.HDC.ICD10==1| light.cancer110$Incidental.acti.DuodenalUlcer.HDC.ICD10==1|light.cancer110$Incidental.acti.GastritisDuodenitis.HDC.ICD10==1|light.cancer110$Incidental.acti.AcuteAppendicitis.HDC.ICD10==1|light.cancer110$Incidental.acti.IrritableBowelSyndrome.HDC.ICD10==1|light.cancer110$Incidental.acti.Cholelithiasis.HDC.ICD10==1|light.cancer110$Incidental.acti.NAFLD.HDC.ICD10==1),])
model2_summary <- summary(cox.daylightAverage.imputedPhot.FullAdjusted)
ExpCoef1_with_CI <- paste0(round(exp(model2_summary$coefficients[1, 1]), 3), " (", round(model2_summary$conf.int[1, 3], 3), " - ", round(model2_summary$conf.int[1, 4], 3), "), ", round(model2_summary$coefficients[1, 5], 3))
results <- rbind(results, data.frame(Model = "Model 2",Nevent = model2_summary$nevent,N = model2_summary$n,ExpCoef1 = ExpCoef1_with_CI))
rm(cox.daylightAverage.imputedPhot.FullAdjusted)
# Model 3
cox.daylightAverage.imputedPhot.FullAdjusted <- coxph(Surv(FUduration.acti.Gastrointestinal.HDC.ICD10, Incidental.acti.Gastrointestinal.HDC.ICD10) ~ daylightAverage.imputedPhot.2gp+age.acti+sex31+ethnic.white21000.2gp+townsend.deprivation.index189+assessment.centre54+Final_Education_FULL+Final_BMI_categories_FULL+Final_Healthy_diet_score_FULL+Final_Smoking_status_FULL+Final_Alcohol_frequency_categories_FULL+photoperiod+MVPA1005M400.Weekly.0.23+acc_sleep_dur_AD_mn.3gp+Family.history.cancer+start.time.of.wear90010.month+Chronotype, data=light.cancer110[!(light.cancer110$Incidental.acti.GastroOesophagealReflux.HDC.ICD10==1|light.cancer110$Incidental.acti.GastricDuodenalUlcer.HDC.ICD10==1|light.cancer110$Incidental.acti.GastricUlcer.HDC.ICD10==1| light.cancer110$Incidental.acti.DuodenalUlcer.HDC.ICD10==1|light.cancer110$Incidental.acti.GastritisDuodenitis.HDC.ICD10==1|light.cancer110$Incidental.acti.AcuteAppendicitis.HDC.ICD10==1|light.cancer110$Incidental.acti.IrritableBowelSyndrome.HDC.ICD10==1|light.cancer110$Incidental.acti.Cholelithiasis.HDC.ICD10==1|light.cancer110$Incidental.acti.NAFLD.HDC.ICD10==1),])
model3_summary <- summary(cox.daylightAverage.imputedPhot.FullAdjusted)
ExpCoef1_with_CI <- paste0(round(exp(model3_summary$coefficients[1, 1]), 3), " (", round(model3_summary$conf.int[1, 3], 3), " - ", round(model3_summary$conf.int[1, 4], 3), "), ", round(model3_summary$coefficients[1, 5], 3))
results <- rbind(results, data.frame(Model = "Model 3",Nevent = model3_summary$nevent,N = model3_summary$n,ExpCoef1 = ExpCoef1_with_CI))
rm(cox.daylightAverage.imputedPhot.FullAdjusted)
write.csv(results, "sentivity-excluderelevantdisorders-daylightAverage.imputedPhot-Gastrointestinal.HDC.csv", row.names = FALSE)

#2gp-daylightAverage.imputedPhot---GI mortality
results <- data.frame(Model = character(0), Nevent = integer(0), N = integer(0), ExpCoef1 = character(0))
# Model 1
cox.daylightAverage.imputedPhot.FullAdjusted <- coxph(Surv(FUduration.acti.Gastrointestinal.Mortality.ICD10, Incidental.acti.Gastrointestinal.Mortality.ICD10) ~ daylightAverage.imputedPhot.2gp+age.acti+sex31, data=light.cancer110[!(light.cancer110$Incidental.acti.GastroOesophagealReflux.HDC.ICD10==1|light.cancer110$Incidental.acti.GastricDuodenalUlcer.HDC.ICD10==1|light.cancer110$Incidental.acti.GastricUlcer.HDC.ICD10==1| light.cancer110$Incidental.acti.DuodenalUlcer.HDC.ICD10==1|light.cancer110$Incidental.acti.GastritisDuodenitis.HDC.ICD10==1|light.cancer110$Incidental.acti.AcuteAppendicitis.HDC.ICD10==1|light.cancer110$Incidental.acti.IrritableBowelSyndrome.HDC.ICD10==1|light.cancer110$Incidental.acti.Cholelithiasis.HDC.ICD10==1|light.cancer110$Incidental.acti.NAFLD.HDC.ICD10==1),])
model1_summary <- summary(cox.daylightAverage.imputedPhot.FullAdjusted)
ExpCoef1_with_CI <- paste0(round(exp(model1_summary$coefficients[1, 1]), 3), " (", round(model1_summary$conf.int[1, 3], 3), " - ", round(model1_summary$conf.int[1, 4], 3), "), ", round(model1_summary$coefficients[1, 5], 3))
results <- rbind(results, data.frame(Model = "Model 1",Nevent = model1_summary$nevent,N = model1_summary$n,ExpCoef1 = ExpCoef1_with_CI))
rm(cox.daylightAverage.imputedPhot.FullAdjusted)
# Model 2
cox.daylightAverage.imputedPhot.FullAdjusted <- coxph(Surv(FUduration.acti.Gastrointestinal.Mortality.ICD10, Incidental.acti.Gastrointestinal.Mortality.ICD10) ~ daylightAverage.imputedPhot.2gp+age.acti+sex31+ethnic.white21000.2gp+townsend.deprivation.index189+assessment.centre54+Final_Education_FULL+Final_BMI_categories_FULL+Final_Healthy_diet_score_FULL+Final_Smoking_status_FULL+Final_Alcohol_frequency_categories_FULL+start.time.of.wear90010.month, data=light.cancer110[!(light.cancer110$Incidental.acti.GastroOesophagealReflux.HDC.ICD10==1|light.cancer110$Incidental.acti.GastricDuodenalUlcer.HDC.ICD10==1|light.cancer110$Incidental.acti.GastricUlcer.HDC.ICD10==1| light.cancer110$Incidental.acti.DuodenalUlcer.HDC.ICD10==1|light.cancer110$Incidental.acti.GastritisDuodenitis.HDC.ICD10==1|light.cancer110$Incidental.acti.AcuteAppendicitis.HDC.ICD10==1|light.cancer110$Incidental.acti.IrritableBowelSyndrome.HDC.ICD10==1|light.cancer110$Incidental.acti.Cholelithiasis.HDC.ICD10==1|light.cancer110$Incidental.acti.NAFLD.HDC.ICD10==1),])
model2_summary <- summary(cox.daylightAverage.imputedPhot.FullAdjusted)
ExpCoef1_with_CI <- paste0(round(exp(model2_summary$coefficients[1, 1]), 3), " (", round(model2_summary$conf.int[1, 3], 3), " - ", round(model2_summary$conf.int[1, 4], 3), "), ", round(model2_summary$coefficients[1, 5], 3))
results <- rbind(results, data.frame(Model = "Model 2",Nevent = model2_summary$nevent,N = model2_summary$n,ExpCoef1 = ExpCoef1_with_CI))
rm(cox.daylightAverage.imputedPhot.FullAdjusted)
# Model 3
cox.daylightAverage.imputedPhot.FullAdjusted <- coxph(Surv(FUduration.acti.Gastrointestinal.Mortality.ICD10, Incidental.acti.Gastrointestinal.Mortality.ICD10) ~ daylightAverage.imputedPhot.2gp+age.acti+sex31+ethnic.white21000.2gp+townsend.deprivation.index189+assessment.centre54+Final_Education_FULL+Final_BMI_categories_FULL+Final_Healthy_diet_score_FULL+Final_Smoking_status_FULL+Final_Alcohol_frequency_categories_FULL+photoperiod+MVPA1005M400.Weekly.0.23+acc_sleep_dur_AD_mn.3gp+Family.history.cancer+start.time.of.wear90010.month+Chronotype, data=light.cancer110[!(light.cancer110$Incidental.acti.GastroOesophagealReflux.HDC.ICD10==1|light.cancer110$Incidental.acti.GastricDuodenalUlcer.HDC.ICD10==1|light.cancer110$Incidental.acti.GastricUlcer.HDC.ICD10==1| light.cancer110$Incidental.acti.DuodenalUlcer.HDC.ICD10==1|light.cancer110$Incidental.acti.GastritisDuodenitis.HDC.ICD10==1|light.cancer110$Incidental.acti.AcuteAppendicitis.HDC.ICD10==1|light.cancer110$Incidental.acti.IrritableBowelSyndrome.HDC.ICD10==1|light.cancer110$Incidental.acti.Cholelithiasis.HDC.ICD10==1|light.cancer110$Incidental.acti.NAFLD.HDC.ICD10==1),])
model3_summary <- summary(cox.daylightAverage.imputedPhot.FullAdjusted)
ExpCoef1_with_CI <- paste0(round(exp(model3_summary$coefficients[1, 1]), 3), " (", round(model3_summary$conf.int[1, 3], 3), " - ", round(model3_summary$conf.int[1, 4], 3), "), ", round(model3_summary$coefficients[1, 5], 3))
results <- rbind(results, data.frame(Model = "Model 3",Nevent = model3_summary$nevent,N = model3_summary$n,ExpCoef1 = ExpCoef1_with_CI))
rm(cox.daylightAverage.imputedPhot.FullAdjusted)
write.csv(results, "sentivity-excluderelevantdisorders-daylightAverage.imputedPhot-Gastrointestinal.Mortality.csv", row.names = FALSE)
                              
#2gp-daylightduration5000.imputedPhot---GI  incidence
results <- data.frame(Model = character(0), Nevent = integer(0), N = integer(0), ExpCoef1 = character(0))
# Model 1
cox.daylightduration5000.imputedPhot.FullAdjusted <- coxph(Surv(FUduration.acti.Gastrointestinal.HDC.ICD10, Incidental.acti.Gastrointestinal.HDC.ICD10) ~ daylightduration5000.imputedPhot.2gp+age.acti+sex31, data=light.cancer110[!(light.cancer110$Incidental.acti.GastroOesophagealReflux.HDC.ICD10==1|light.cancer110$Incidental.acti.GastricDuodenalUlcer.HDC.ICD10==1|light.cancer110$Incidental.acti.GastricUlcer.HDC.ICD10==1| light.cancer110$Incidental.acti.DuodenalUlcer.HDC.ICD10==1|light.cancer110$Incidental.acti.GastritisDuodenitis.HDC.ICD10==1|light.cancer110$Incidental.acti.AcuteAppendicitis.HDC.ICD10==1|light.cancer110$Incidental.acti.IrritableBowelSyndrome.HDC.ICD10==1|light.cancer110$Incidental.acti.Cholelithiasis.HDC.ICD10==1|light.cancer110$Incidental.acti.NAFLD.HDC.ICD10==1),])
model1_summary <- summary(cox.daylightduration5000.imputedPhot.FullAdjusted)
ExpCoef1_with_CI <- paste0(round(exp(model1_summary$coefficients[1, 1]), 3), " (", round(model1_summary$conf.int[1, 3], 3), " - ", round(model1_summary$conf.int[1, 4], 3), "), ", round(model1_summary$coefficients[1, 5], 3))
results <- rbind(results, data.frame(Model = "Model 1",Nevent = model1_summary$nevent,N = model1_summary$n,ExpCoef1 = ExpCoef1_with_CI))
rm(cox.daylightduration5000.imputedPhot.FullAdjusted)
# Model 2
cox.daylightduration5000.imputedPhot.FullAdjusted <- coxph(Surv(FUduration.acti.Gastrointestinal.HDC.ICD10, Incidental.acti.Gastrointestinal.HDC.ICD10) ~ daylightduration5000.imputedPhot.2gp+age.acti+sex31+ethnic.white21000.2gp+townsend.deprivation.index189+assessment.centre54+Final_Education_FULL+Final_BMI_categories_FULL+Final_Healthy_diet_score_FULL+Final_Smoking_status_FULL+Final_Alcohol_frequency_categories_FULL+start.time.of.wear90010.month, data=light.cancer110[!(light.cancer110$Incidental.acti.GastroOesophagealReflux.HDC.ICD10==1|light.cancer110$Incidental.acti.GastricDuodenalUlcer.HDC.ICD10==1|light.cancer110$Incidental.acti.GastricUlcer.HDC.ICD10==1| light.cancer110$Incidental.acti.DuodenalUlcer.HDC.ICD10==1|light.cancer110$Incidental.acti.GastritisDuodenitis.HDC.ICD10==1|light.cancer110$Incidental.acti.AcuteAppendicitis.HDC.ICD10==1|light.cancer110$Incidental.acti.IrritableBowelSyndrome.HDC.ICD10==1|light.cancer110$Incidental.acti.Cholelithiasis.HDC.ICD10==1|light.cancer110$Incidental.acti.NAFLD.HDC.ICD10==1),])
model2_summary <- summary(cox.daylightduration5000.imputedPhot.FullAdjusted)
ExpCoef1_with_CI <- paste0(round(exp(model2_summary$coefficients[1, 1]), 3), " (", round(model2_summary$conf.int[1, 3], 3), " - ", round(model2_summary$conf.int[1, 4], 3), "), ", round(model2_summary$coefficients[1, 5], 3))
results <- rbind(results, data.frame(Model = "Model 2",Nevent = model2_summary$nevent,N = model2_summary$n,ExpCoef1 = ExpCoef1_with_CI))
rm(cox.daylightduration5000.imputedPhot.FullAdjusted)
# Model 3
cox.daylightduration5000.imputedPhot.FullAdjusted <- coxph(Surv(FUduration.acti.Gastrointestinal.HDC.ICD10, Incidental.acti.Gastrointestinal.HDC.ICD10) ~ daylightduration5000.imputedPhot.2gp+age.acti+sex31+ethnic.white21000.2gp+townsend.deprivation.index189+assessment.centre54+Final_Education_FULL+Final_BMI_categories_FULL+Final_Healthy_diet_score_FULL+Final_Smoking_status_FULL+Final_Alcohol_frequency_categories_FULL+photoperiod+MVPA1005M400.Weekly.0.23+acc_sleep_dur_AD_mn.3gp+Family.history.cancer+start.time.of.wear90010.month+Chronotype, data=light.cancer110[!(light.cancer110$Incidental.acti.GastroOesophagealReflux.HDC.ICD10==1|light.cancer110$Incidental.acti.GastricDuodenalUlcer.HDC.ICD10==1|light.cancer110$Incidental.acti.GastricUlcer.HDC.ICD10==1| light.cancer110$Incidental.acti.DuodenalUlcer.HDC.ICD10==1|light.cancer110$Incidental.acti.GastritisDuodenitis.HDC.ICD10==1|light.cancer110$Incidental.acti.AcuteAppendicitis.HDC.ICD10==1|light.cancer110$Incidental.acti.IrritableBowelSyndrome.HDC.ICD10==1|light.cancer110$Incidental.acti.Cholelithiasis.HDC.ICD10==1|light.cancer110$Incidental.acti.NAFLD.HDC.ICD10==1),])
model3_summary <- summary(cox.daylightduration5000.imputedPhot.FullAdjusted)
ExpCoef1_with_CI <- paste0(round(exp(model3_summary$coefficients[1, 1]), 3), " (", round(model3_summary$conf.int[1, 3], 3), " - ", round(model3_summary$conf.int[1, 4], 3), "), ", round(model3_summary$coefficients[1, 5], 3))
results <- rbind(results, data.frame(Model = "Model 3",Nevent = model3_summary$nevent,N = model3_summary$n,ExpCoef1 = ExpCoef1_with_CI))
rm(cox.daylightduration5000.imputedPhot.FullAdjusted)
write.csv(results, "sentivity-excluderelevantdisorders-daylightduration5000.imputedPhot-Gastrointestinal.HDC.csv", row.names = FALSE)

#2gp-daylightduration5000.imputedPhot---GI mortality
results <- data.frame(Model = character(0), Nevent = integer(0), N = integer(0), ExpCoef1 = character(0))
# Model 1
cox.daylightduration5000.imputedPhot.FullAdjusted <- coxph(Surv(FUduration.acti.Gastrointestinal.Mortality.ICD10, Incidental.acti.Gastrointestinal.Mortality.ICD10) ~ daylightduration5000.imputedPhot.2gp+age.acti+sex31, data=light.cancer110[!(light.cancer110$Incidental.acti.GastroOesophagealReflux.HDC.ICD10==1|light.cancer110$Incidental.acti.GastricDuodenalUlcer.HDC.ICD10==1|light.cancer110$Incidental.acti.GastricUlcer.HDC.ICD10==1| light.cancer110$Incidental.acti.DuodenalUlcer.HDC.ICD10==1|light.cancer110$Incidental.acti.GastritisDuodenitis.HDC.ICD10==1|light.cancer110$Incidental.acti.AcuteAppendicitis.HDC.ICD10==1|light.cancer110$Incidental.acti.IrritableBowelSyndrome.HDC.ICD10==1|light.cancer110$Incidental.acti.Cholelithiasis.HDC.ICD10==1|light.cancer110$Incidental.acti.NAFLD.HDC.ICD10==1),])
model1_summary <- summary(cox.daylightduration5000.imputedPhot.FullAdjusted)
ExpCoef1_with_CI <- paste0(round(exp(model1_summary$coefficients[1, 1]), 3), " (", round(model1_summary$conf.int[1, 3], 3), " - ", round(model1_summary$conf.int[1, 4], 3), "), ", round(model1_summary$coefficients[1, 5], 3))
results <- rbind(results, data.frame(Model = "Model 1",Nevent = model1_summary$nevent,N = model1_summary$n,ExpCoef1 = ExpCoef1_with_CI))
rm(cox.daylightduration5000.imputedPhot.FullAdjusted)
# Model 2
cox.daylightduration5000.imputedPhot.FullAdjusted <- coxph(Surv(FUduration.acti.Gastrointestinal.Mortality.ICD10, Incidental.acti.Gastrointestinal.Mortality.ICD10) ~ daylightduration5000.imputedPhot.2gp+age.acti+sex31+ethnic.white21000.2gp+townsend.deprivation.index189+assessment.centre54+Final_Education_FULL+Final_BMI_categories_FULL+Final_Healthy_diet_score_FULL+Final_Smoking_status_FULL+Final_Alcohol_frequency_categories_FULL+start.time.of.wear90010.month, data=light.cancer110[!(light.cancer110$Incidental.acti.GastroOesophagealReflux.HDC.ICD10==1|light.cancer110$Incidental.acti.GastricDuodenalUlcer.HDC.ICD10==1|light.cancer110$Incidental.acti.GastricUlcer.HDC.ICD10==1| light.cancer110$Incidental.acti.DuodenalUlcer.HDC.ICD10==1|light.cancer110$Incidental.acti.GastritisDuodenitis.HDC.ICD10==1|light.cancer110$Incidental.acti.AcuteAppendicitis.HDC.ICD10==1|light.cancer110$Incidental.acti.IrritableBowelSyndrome.HDC.ICD10==1|light.cancer110$Incidental.acti.Cholelithiasis.HDC.ICD10==1|light.cancer110$Incidental.acti.NAFLD.HDC.ICD10==1),])
model2_summary <- summary(cox.daylightduration5000.imputedPhot.FullAdjusted)
ExpCoef1_with_CI <- paste0(round(exp(model2_summary$coefficients[1, 1]), 3), " (", round(model2_summary$conf.int[1, 3], 3), " - ", round(model2_summary$conf.int[1, 4], 3), "), ", round(model2_summary$coefficients[1, 5], 3))
results <- rbind(results, data.frame(Model = "Model 2",Nevent = model2_summary$nevent,N = model2_summary$n,ExpCoef1 = ExpCoef1_with_CI))
rm(cox.daylightduration5000.imputedPhot.FullAdjusted)
# Model 3
cox.daylightduration5000.imputedPhot.FullAdjusted <- coxph(Surv(FUduration.acti.Gastrointestinal.Mortality.ICD10, Incidental.acti.Gastrointestinal.Mortality.ICD10) ~ daylightduration5000.imputedPhot.2gp+age.acti+sex31+ethnic.white21000.2gp+townsend.deprivation.index189+assessment.centre54+Final_Education_FULL+Final_BMI_categories_FULL+Final_Healthy_diet_score_FULL+Final_Smoking_status_FULL+Final_Alcohol_frequency_categories_FULL+photoperiod+MVPA1005M400.Weekly.0.23+acc_sleep_dur_AD_mn.3gp+Family.history.cancer+start.time.of.wear90010.month+Chronotype, data=light.cancer110[!(light.cancer110$Incidental.acti.GastroOesophagealReflux.HDC.ICD10==1|light.cancer110$Incidental.acti.GastricDuodenalUlcer.HDC.ICD10==1|light.cancer110$Incidental.acti.GastricUlcer.HDC.ICD10==1| light.cancer110$Incidental.acti.DuodenalUlcer.HDC.ICD10==1|light.cancer110$Incidental.acti.GastritisDuodenitis.HDC.ICD10==1|light.cancer110$Incidental.acti.AcuteAppendicitis.HDC.ICD10==1|light.cancer110$Incidental.acti.IrritableBowelSyndrome.HDC.ICD10==1|light.cancer110$Incidental.acti.Cholelithiasis.HDC.ICD10==1|light.cancer110$Incidental.acti.NAFLD.HDC.ICD10==1),])
model3_summary <- summary(cox.daylightduration5000.imputedPhot.FullAdjusted)
ExpCoef1_with_CI <- paste0(round(exp(model3_summary$coefficients[1, 1]), 3), " (", round(model3_summary$conf.int[1, 3], 3), " - ", round(model3_summary$conf.int[1, 4], 3), "), ", round(model3_summary$coefficients[1, 5], 3))
results <- rbind(results, data.frame(Model = "Model 3",Nevent = model3_summary$nevent,N = model3_summary$n,ExpCoef1 = ExpCoef1_with_CI))
rm(cox.daylightduration5000.imputedPhot.FullAdjusted)
write.csv(results, "sentivity-excluderelevantdisorders-daylightduration5000.imputedPhot-Gastrointestinal.Mortality.csv", row.names = FALSE)

light.cancer110 <- read.csv("D:/light-cancer/light.cancer110.csv")
#5.sensitivity analysis-using the competing risk regression model
library(cmprsk)
library(aod)
library(survival)
library(rms)
library(foreign)

data.imputedCMP <- light.cancer110
# 遍历每一行，检查第 255 列到第 338 列的值，跳过NA的行
data.imputedCMP$Incidental.acti.AllCause.HDC.ICD10 <- apply(data.imputedCMP[, 255:338], 1, function(x) {
  # 如果行中存在NA值，则跳过该行
  if (any(is.na(x))) {
    return(NA)
  }
  # 如果该行中存在1，则设置为1，否则设置为0
  if (any(x == 1)) {
    return(1)
  } else {
    return(0)
  }
})
frq(data.imputedCMP$Incidental.acti.AllCause.HDC.ICD10)
str(data.imputedCMP)


#daylightduration5000.imputedPhot-----daylightduration5000.imputedPhot
attach(data.imputedCMP)
#outcome cmp-----incidence
data.imputedCMP$Incidental.acti.Pancreascmp.incidence[data.imputedCMP$Incidental.acti.Pancreas.HDC.ICD10 == 0 & data.imputedCMP$Incidental.acti.AllCause.HDC.ICD10 == 1] <- 2
data.imputedCMP$Incidental.acti.Pancreascmp.incidence[data.imputedCMP$Incidental.acti.Pancreas.HDC.ICD10 == 0 & data.imputedCMP$Incidental.acti.AllCause.HDC.ICD10 == 0] <- 0
data.imputedCMP$Incidental.acti.Pancreascmp.incidence[data.imputedCMP$Incidental.acti.Pancreas.HDC.ICD10 == 1] <- 1
data.imputedCMP$Incidental.acti.Pancreascmp.incidence <- as.factor(data.imputedCMP$Incidental.acti.Pancreascmp.incidence)

library(sjmisc)
frq(data.imputedCMP$Incidental.acti.Pancreascmp.incidence)
str(data.imputedCMP)
frq(light.cancer110$Chronotype)
# cov models exposure and covariates
#1.GI cacner incidence--------------------------------------------------------------
cov.model3 <- data.frame(daylightduration5000.imputedPhot.2gp2 = ifelse(data.imputedCMP$daylightduration5000.imputedPhot.2gp == 2, 1, 0),
                         age.acti = data.imputedCMP$age.acti,
                         sex31 = data.imputedCMP$sex31,
                         ethnic.white21000.2gp = data.imputedCMP$ethnic.white21000.2gp,
                         townsend.deprivation.index189 = data.imputedCMP$townsend.deprivation.index189,
                         assessment.centre542 = ifelse(data.imputedCMP$assessment.centre54 == 2, 1, 0),
                         assessment.centre543 = ifelse(data.imputedCMP$assessment.centre54 == 3, 1, 0),
                         Final_Education_FULL = data.imputedCMP$Final_Education_FULL,
                         Final_BMI_categories_FULL = data.imputedCMP$Final_BMI_categories_FULL,
                         Final_Healthy_diet_score_FULL = data.imputedCMP$Final_Healthy_diet_score_FULL,
                         Final_Smoking_status_FULL = data.imputedCMP$Final_Smoking_status_FULL,
                         Final_Alcohol_frequency_categories_FULL = data.imputedCMP$Final_Alcohol_frequency_categories_FULL, 
                         photoperiod = data.imputedCMP$photoperiod,
                         start.time.of.wear90010.month = data.imputedCMP$start.time.of.wear90010.month,
                         MVPA1005M400.Weekly.0.23 =data.imputedCMP$MVPA1005M400.Weekly.0.23,
                         acc_sleep_dur_AD_mn.3gp2 = ifelse(data.imputedCMP$acc_sleep_dur_AD_mn.3gp == 2, 1, 0),
                         acc_sleep_dur_AD_mn.3gp3 = ifelse(data.imputedCMP$acc_sleep_dur_AD_mn.3gp == 3, 1, 0),
                         Chronotype.4gp = ifelse(data.imputedCMP$Chronotype == 4, 1, 0),
                         Chronotype.4gp = ifelse(data.imputedCMP$Chronotype == 3, 1, 0),
                         Chronotype.4gp = ifelse(data.imputedCMP$Chronotype == 2, 1, 0),
                         Family.history.cancer = data.imputedCMP$Family.history.cancer)
str(cov.model3)
cov.model2 <- data.frame(daylightduration5000.imputedPhot.2gp2 = ifelse(data.imputedCMP$daylightduration5000.imputedPhot.2gp == 2, 1, 0),
                         age.acti = data.imputedCMP$age.acti,
                         sex31 = data.imputedCMP$sex31,
                         ethnic.white21000.2gp = data.imputedCMP$ethnic.white21000.2gp,
                         townsend.deprivation.index189 = data.imputedCMP$townsend.deprivation.index189,
                         assessment.centre542 = ifelse(data.imputedCMP$assessment.centre54 == 2, 1, 0),
                         assessment.centre543 = ifelse(data.imputedCMP$assessment.centre54 == 3, 1, 0),
                         Final_Education_FULL = data.imputedCMP$Final_Education_FULL,
                         Final_BMI_categories_FULL = data.imputedCMP$Final_BMI_categories_FULL,
                         Final_Healthy_diet_score_FULL = data.imputedCMP$Final_Healthy_diet_score_FULL,
                         Final_Smoking_status_FULL = data.imputedCMP$Final_Smoking_status_FULL,
                         start.time.of.wear90010.month = data.imputedCMP$start.time.of.wear90010.month,
                         Final_Alcohol_frequency_categories_FULL = data.imputedCMP$Final_Alcohol_frequency_categories_FULL)
str(cov.model2)
cov.model1 <- data.frame(daylightduration5000.imputedPhot.2gp2 = ifelse(data.imputedCMP$daylightduration5000.imputedPhot.2gp == 2, 1, 0),
                         age.acti = data.imputedCMP$age.acti,
                         sex31 = data.imputedCMP$sex31)
str(cov.model1)
attach(data.imputedCMP)
mod <- crr(FUduration.acti.Pancreas.HDC.ICD10,Incidental.acti.Pancreas.HDC.ICD10,cov.model3, failcode= 1, cencode= 0)
summary(mod)
rm(mod)
mod <- crr(FUduration.acti.Pancreas.HDC.ICD10,Incidental.acti.Pancreas.HDC.ICD10,cov.model2, failcode= 1, cencode= 0)
summary(mod)
rm(mod)
mod <- crr(FUduration.acti.Pancreas.HDC.ICD10,Incidental.acti.Pancreas.HDC.ICD10,cov.model1, failcode= 1, cencode= 0)
summary(mod)
rm(mod)
extract_crr_results <- function(mod, model_name) {
  coef_estimates <- summary(mod)$coef
  conf_int <- summary(mod)$conf.int
  p_values <- coef_estimates[, 5]  # 提取 p 值
  
  # 格式化 p 值，保留完整小数位数（科学计数法）
  formatted_p_values <- format.pval(p_values, digits = 10, scientific = TRUE)
  
  exp_coef <- exp(coef_estimates[, 1])
  ci_lower <- conf_int[, 3]
  ci_upper <- conf_int[, 4]
  
  formatted_results <- paste0(
    round(exp_coef, 2), " (", round(ci_lower, 2), "-", round(ci_upper, 2), ")"
  )
  
  combined_results <- paste0(
    formatted_results, ", p=", formatted_p_values
  )
  
  data.frame(
    model = model_name,
    variable = rownames(coef_estimates),
    combined_results = combined_results
  )
}

# 计算模型
mod3 <- crr(FUduration.acti.Pancreas.HDC.ICD10, Incidental.acti.Pancreas.HDC.ICD10, cov.model3, failcode = 1, cencode = 0)
mod2 <- crr(FUduration.acti.Pancreas.HDC.ICD10, Incidental.acti.Pancreas.HDC.ICD10, cov.model2, failcode = 1, cencode = 0)
mod1 <- crr(FUduration.acti.Pancreas.HDC.ICD10, Incidental.acti.Pancreas.HDC.ICD10, cov.model1, failcode = 1, cencode = 0)

# 提取结果并输出
results_mod3 <- extract_crr_results(mod3, "Model 3")
results_mod2 <- extract_crr_results(mod2, "Model 2")
results_mod1 <- extract_crr_results(mod1, "Model 1")
combined_results <- rbind(results_mod3, results_mod2, results_mod1)
print(combined_results)

# 保存为 CSV 文件
write.csv(combined_results, file = "competing risk model-daylightduration5000.imputedPhot-Pancreas.HDC.csv", row.names = FALSE)

attach(data.imputedCMP)
#outcome cmp-----incidence
data.imputedCMP$Incidental.acti.Pancreascmp.Mortality[Incidental.acti.Pancreas.Mortality.ICD10 == 0 & Incidental.acti.AllCause.Mortality.ICD10 == 1] <- 2
data.imputedCMP$Incidental.acti.Pancreascmp.Mortality[Incidental.acti.Pancreas.Mortality.ICD10 == 0 & Incidental.acti.AllCause.Mortality.ICD10 == 0] <- 0
data.imputedCMP$Incidental.acti.Pancreascmp.Mortality[Incidental.acti.Pancreas.Mortality.ICD10 == 1] <- 1
data.imputedCMP$Incidental.acti.Pancreascmp.Mortality <- as.factor(data.imputedCMP$Incidental.acti.Pancreascmp.Mortality)

library(sjmisc)
frq(data.imputedCMP$Incidental.acti.Pancreascmp.Mortality)
str(data.imputedCMP)
# cov models exposure and covariates
#1.daylightduration5000.imputedPhot--------------------------------------------------------------
cov.model3 <- data.frame(daylightduration5000.imputedPhot.2gp2 = ifelse(data.imputedCMP$daylightduration5000.imputedPhot.2gp == 2, 1, 0),
                         age.acti = data.imputedCMP$age.acti,
                         sex31 = data.imputedCMP$sex31,
                         ethnic.white21000.2gp = data.imputedCMP$ethnic.white21000.2gp,
                         townsend.deprivation.index189 = data.imputedCMP$townsend.deprivation.index189,
                         assessment.centre542 = ifelse(data.imputedCMP$assessment.centre54 == 2, 1, 0),
                         assessment.centre543 = ifelse(data.imputedCMP$assessment.centre54 == 3, 1, 0),
                         Final_Education_FULL = data.imputedCMP$Final_Education_FULL,
                         Final_BMI_categories_FULL = data.imputedCMP$Final_BMI_categories_FULL,
                         Final_Healthy_diet_score_FULL = data.imputedCMP$Final_Healthy_diet_score_FULL,
                         Final_Smoking_status_FULL = data.imputedCMP$Final_Smoking_status_FULL,
                         Final_Alcohol_frequency_categories_FULL = data.imputedCMP$Final_Alcohol_frequency_categories_FULL, 
                         photoperiod = data.imputedCMP$photoperiod,
                         start.time.of.wear90010.month = data.imputedCMP$start.time.of.wear90010.month,
                         MVPA1005M400.Weekly.0.23 =data.imputedCMP$MVPA1005M400.Weekly.0.23,
                         acc_sleep_dur_AD_mn.3gp2 = ifelse(data.imputedCMP$acc_sleep_dur_AD_mn.3gp == 2, 1, 0),
                         acc_sleep_dur_AD_mn.3gp3 = ifelse(data.imputedCMP$acc_sleep_dur_AD_mn.3gp == 3, 1, 0),
                         Chronotype.4gp = ifelse(data.imputedCMP$Chronotype == 4, 1, 0),
                         Chronotype.4gp = ifelse(data.imputedCMP$Chronotype == 3, 1, 0),
                         Chronotype.4gp = ifelse(data.imputedCMP$Chronotype == 2, 1, 0),
                         Family.history.cancer = data.imputedCMP$Family.history.cancer)
str(cov.model3)
cov.model2 <- data.frame(daylightduration5000.imputedPhot.2gp2 = ifelse(data.imputedCMP$daylightduration5000.imputedPhot.2gp == 2, 1, 0),
                         age.acti = data.imputedCMP$age.acti,
                         sex31 = data.imputedCMP$sex31,
                         ethnic.white21000.2gp = data.imputedCMP$ethnic.white21000.2gp,
                         townsend.deprivation.index189 = data.imputedCMP$townsend.deprivation.index189,
                         assessment.centre542 = ifelse(data.imputedCMP$assessment.centre54 == 2, 1, 0),
                         assessment.centre543 = ifelse(data.imputedCMP$assessment.centre54 == 3, 1, 0),
                         Final_Education_FULL = data.imputedCMP$Final_Education_FULL,
                         Final_BMI_categories_FULL = data.imputedCMP$Final_BMI_categories_FULL,
                         Final_Healthy_diet_score_FULL = data.imputedCMP$Final_Healthy_diet_score_FULL,
                         Final_Smoking_status_FULL = data.imputedCMP$Final_Smoking_status_FULL,
                         start.time.of.wear90010.month = data.imputedCMP$start.time.of.wear90010.month,
                         Final_Alcohol_frequency_categories_FULL = data.imputedCMP$Final_Alcohol_frequency_categories_FULL)
str(cov.model2)
cov.model1 <- data.frame(daylightduration5000.imputedPhot.2gp2 = ifelse(data.imputedCMP$daylightduration5000.imputedPhot.2gp == 2, 1, 0),
                         age.acti = data.imputedCMP$age.acti,
                         sex31 = data.imputedCMP$sex31)
str(cov.model1)
attach(data.imputedCMP)
mod <- crr(FUduration.acti.Pancreas.Mortality.ICD10,Incidental.acti.Pancreas.Mortality.ICD10,cov.model3, failcode= 1, cencode= 0)
summary(mod)
rm(mod)
mod <- crr(FUduration.acti.Pancreas.Mortality.ICD10,Incidental.acti.Pancreas.Mortality.ICD10,cov.model2, failcode= 1, cencode= 0)
summary(mod)
rm(mod)
mod <- crr(FUduration.acti.Pancreas.Mortality.ICD10,Incidental.acti.Pancreas.Mortality.ICD10,cov.model1, failcode= 1, cencode= 0)
summary(mod)
rm(mod)
extract_crr_results <- function(mod, model_name) {
  coef_estimates <- summary(mod)$coef
  conf_int <- summary(mod)$conf.int
  p_values <- coef_estimates[, 5]  # 提取 p 值
  
  # 格式化 p 值，保留完整小数位数（科学计数法）
  formatted_p_values <- format.pval(p_values, digits = 10, scientific = TRUE)
  
  exp_coef <- exp(coef_estimates[, 1])
  ci_lower <- conf_int[, 3]
  ci_upper <- conf_int[, 4]
  
  formatted_results <- paste0(
    round(exp_coef, 2), " (", round(ci_lower, 2), "-", round(ci_upper, 2), ")"
  )
  
  combined_results <- paste0(
    formatted_results, ", p=", formatted_p_values
  )
  
  data.frame(
    model = model_name,
    variable = rownames(coef_estimates),
    combined_results = combined_results
  )
}

# 计算模型
mod3 <- crr(FUduration.acti.Pancreas.Mortality.ICD10, Incidental.acti.Pancreas.Mortality.ICD10, cov.model3, failcode = 1, cencode = 0)
mod2 <- crr(FUduration.acti.Pancreas.Mortality.ICD10, Incidental.acti.Pancreas.Mortality.ICD10, cov.model2, failcode = 1, cencode = 0)
mod1 <- crr(FUduration.acti.Pancreas.Mortality.ICD10, Incidental.acti.Pancreas.Mortality.ICD10, cov.model1, failcode = 1, cencode = 0)

# 提取结果并输出
results_mod3 <- extract_crr_results(mod3, "Model 3")
results_mod2 <- extract_crr_results(mod2, "Model 2")
results_mod1 <- extract_crr_results(mod1, "Model 1")
combined_results <- rbind(results_mod3, results_mod2, results_mod1)
print(combined_results)

# 保存为 CSV 文件
write.csv(combined_results, file = "competing risk model-daylightduration5000.imputedPhot-Pancreas.Mortality.csv", row.names = FALSE)



#interaction analysis
#1.age two groups: >65 and <=65 
#暴露*交互因素，交互因素不重复校正
#All cause mortality and cancer mortality 
library(survival)#additive interaction
install.packages("xfun")
library(interactionR)#additive interaction
colnames(light.cancer110)
frq(light.cancer110$sex31.2gp)
#1.age.acti.2gp65--interaction analysis 
#Model3
mean_value <- mean(light.cancer110$daylightduration5000.imputedPhot, na.rm = TRUE)

# 创建新变量，基于均值进行分组
light.cancer110$daylightduration5000.imputedPhot.3gp <- ifelse(light.cancer110$daylightduration5000.imputedPhot <= mean_value, 0, 1)

#light.cancer110$age.acti.2gp65[light.cancer110$age.acti <= 65]<-0
#light.cancer110$age.acti.2gp65[light.cancer110$age.acti >65]<-1
#1.1 IOindex.median.2gp———— GI mortality
cox.daylightduration5000.imputedPhot.FullAdjusted.all <- coxph(Surv(FUduration.acti.ColorectalCancer.Mortality.ICD10, Incidental.acti.ColorectalCancer.Mortality.ICD10) ~ daylightduration5000.imputedPhot.3gp *age.acti.2gp65+sex31+ethnic.white21000.2gp+townsend.deprivation.index189+assessment.centre54+Final_Education_FULL+Final_BMI_categories_FULL+Final_Healthy_diet_score_FULL+Final_Smoking_status_FULL+Final_Alcohol_frequency_categories_FULL+photoperiod+MVPA1005M400.Weekly.0.23+acc_sleep_dur_AD_mn.3gp+Family.history.cancer+start.time.of.wear90010.month+Chronotype,data = light.cancer110);summary(cox.daylightduration5000.imputedPhot.FullAdjusted.all)
table_object1 = interactionR(cox.daylightduration5000.imputedPhot.FullAdjusted.all, exposure_names = c("daylightduration5000.imputedPhot.3gp", "age.acti.2gp65"), ci.type = "delta", ci.level = 0.95, em = FALSE, recode = F);table_object1$dframe 

#1.1 IOindex.median.2gp———— GI incidence
cox.daylightduration5000.imputedPhot.FullAdjusted.all <- coxph(Surv(FUduration.acti.ColorectalCancer.HDC.ICD10, Incidental.acti.ColorectalCancer.HDC.ICD10) ~ daylightduration5000.imputedPhot.3gp *age.acti.2gp65+sex31+ethnic.white21000.2gp+townsend.deprivation.index189+assessment.centre54+Final_Education_FULL+Final_BMI_categories_FULL+Final_Healthy_diet_score_FULL+Final_Smoking_status_FULL+Final_Alcohol_frequency_categories_FULL+photoperiod+MVPA1005M400.Weekly.0.23+acc_sleep_dur_AD_mn.3gp+Family.history.cancer+start.time.of.wear90010.month+Chronotype,data = light.cancer110);summary(cox.daylightduration5000.imputedPhot.FullAdjusted.all)
table_object2 = interactionR(cox.daylightduration5000.imputedPhot.FullAdjusted.all, exposure_names = c("daylightduration5000.imputedPhot.3gp", "age.acti.2gp65"), ci.type = "delta", ci.level = 0.95, em = FALSE, recode = F);table_object2$dframe 
table_object1$dframe$source <- "GI mortality"
table_object2$dframe$source <- "GI incidence"
merged_table <- rbind(table_object1$dframe, table_object2$dframe)
write.csv(merged_table, file = "interaction-age65-ColorectalCancer-daylightduration5000.imputedPhot.csv", row.names = FALSE)

#2.sex two groups: male and female
#frq(light.cancer110$sex31)
#light.cancer110$sex31.2gp[light.cancer110$sex31 ==1]<-0
#light.cancer110$sex31.2gp[light.cancer110$sex31 ==2]<-1

#1.1 IOindex.median.2gp———— GI mortality
cox.daylightduration5000.imputedPhot.FullAdjusted.all <- coxph(Surv(FUduration.acti.ColorectalCancer.Mortality.ICD10, Incidental.acti.ColorectalCancer.Mortality.ICD10) ~ daylightduration5000.imputedPhot.3gp *sex31.2gp+age.acti+ethnic.white21000.2gp+townsend.deprivation.index189+assessment.centre54+Final_Education_FULL+Final_BMI_categories_FULL+Final_Healthy_diet_score_FULL+Final_Smoking_status_FULL+Final_Alcohol_frequency_categories_FULL+photoperiod+MVPA1005M400.Weekly.0.23+acc_sleep_dur_AD_mn.3gp+Family.history.cancer+start.time.of.wear90010.month+Chronotype,data = light.cancer110);summary(cox.daylightduration5000.imputedPhot.FullAdjusted.all)
table_object1 = interactionR(cox.daylightduration5000.imputedPhot.FullAdjusted.all, exposure_names = c("daylightduration5000.imputedPhot.3gp", "sex31.2gp"), ci.type = "delta", ci.level = 0.95, em = FALSE, recode = F);table_object1$dframe 
#1.1 IOindex.median.2gp———— GI incidence
cox.daylightduration5000.imputedPhot.FullAdjusted.all <- coxph(Surv(FUduration.acti.ColorectalCancer.HDC.ICD10, Incidental.acti.ColorectalCancer.HDC.ICD10) ~ daylightduration5000.imputedPhot.3gp *sex31.2gp+age.acti+ethnic.white21000.2gp+townsend.deprivation.index189+assessment.centre54+Final_Education_FULL+Final_BMI_categories_FULL+Final_Healthy_diet_score_FULL+Final_Smoking_status_FULL+Final_Alcohol_frequency_categories_FULL+photoperiod+MVPA1005M400.Weekly.0.23+acc_sleep_dur_AD_mn.3gp+Family.history.cancer+start.time.of.wear90010.month+Chronotype,data = light.cancer110);summary(cox.daylightduration5000.imputedPhot.FullAdjusted.all)
table_object2 = interactionR(cox.daylightduration5000.imputedPhot.FullAdjusted.all, exposure_names = c("daylightduration5000.imputedPhot.3gp", "sex31.2gp"), ci.type = "delta", ci.level = 0.95, em = FALSE, recode = F);table_object2$dframe 
table_object1$dframe$source <- "GI mortality"
table_object2$dframe$source <- "GI incidence"
merged_table <- rbind(table_object1$dframe, table_object2$dframe)
write.csv(merged_table, file = "interaction-sex-ColorectalCancer-daylightduration5000.imputedPhot.csv", row.names = FALSE)

#3.smoking status: daily and never or stoped during the treatment
#light.cancer110$Final_Smoking_status_FULL.2gp[light.cancer110$Final_Smoking_status_FULL<=1]<-0
#light.cancer110$Final_Smoking_status_FULL.2gp[light.cancer110$Final_Smoking_status_FULL>=2]<-1
#1.1 IOindex.median.2gp———— GI mortality
cox.daylightduration5000.imputedPhot.FullAdjusted.all <- coxph(Surv(FUduration.acti.ColorectalCancer.Mortality.ICD10, Incidental.acti.ColorectalCancer.Mortality.ICD10) ~ daylightduration5000.imputedPhot.3gp *Final_Smoking_status_FULL.2gp+age.acti+sex31+ethnic.white21000.2gp+townsend.deprivation.index189+assessment.centre54+Final_Education_FULL+Final_BMI_categories_FULL+Final_Healthy_diet_score_FULL+Final_Alcohol_frequency_categories_FULL+photoperiod+MVPA1005M400.Weekly.0.23+acc_sleep_dur_AD_mn.3gp+Family.history.cancer+start.time.of.wear90010.month+Chronotype,data = light.cancer110);summary(cox.daylightduration5000.imputedPhot.FullAdjusted.all)
table_object1 = interactionR(cox.daylightduration5000.imputedPhot.FullAdjusted.all, exposure_names = c("daylightduration5000.imputedPhot.3gp", "Final_Smoking_status_FULL.2gp"), ci.type = "delta", ci.level = 0.95, em = FALSE, recode = F);table_object1$dframe 
#1.1 IOindex.median.2gp———— GI incidence
cox.daylightduration5000.imputedPhot.FullAdjusted.all <- coxph(Surv(FUduration.acti.ColorectalCancer.HDC.ICD10, Incidental.acti.ColorectalCancer.HDC.ICD10) ~ daylightduration5000.imputedPhot.3gp *Final_Smoking_status_FULL.2gp+age.acti+sex31+ethnic.white21000.2gp+townsend.deprivation.index189+assessment.centre54+Final_Education_FULL+Final_BMI_categories_FULL+Final_Healthy_diet_score_FULL+Final_Alcohol_frequency_categories_FULL+photoperiod+MVPA1005M400.Weekly.0.23+acc_sleep_dur_AD_mn.3gp+Family.history.cancer+start.time.of.wear90010.month+Chronotype,data = light.cancer110);summary(cox.daylightduration5000.imputedPhot.FullAdjusted.all)
table_object2 = interactionR(cox.daylightduration5000.imputedPhot.FullAdjusted.all, exposure_names = c("daylightduration5000.imputedPhot.3gp", "Final_Smoking_status_FULL.2gp"), ci.type = "delta", ci.level = 0.95, em = FALSE, recode = F);table_object2$dframe 
table_object1$dframe$source <- "GI mortality"
table_object2$dframe$source <- "GI incidence"
merged_table <- rbind(table_object1$dframe, table_object2$dframe)
write.csv(merged_table, file = "interaction-Smoking-ColorectalCancer-daylightduration5000.imputedPhot.csv", row.names = FALSE)

#4.alcohol consumption: alcohol consumption and non-alcohol consumption
#light.cancer110$Final_Alcohol_frequency_categories_FULL.2gp[light.cancer110$Final_Alcohol_frequency_categories_FULL<=1]<-0
#light.cancer110$Final_Alcohol_frequency_categories_FULL.2gp[light.cancer110$Final_Alcohol_frequency_categories_FULL>=2]<-1
#1.1 IOindex.median.2gp———— GI mortality
cox.daylightduration5000.imputedPhot.FullAdjusted.all <- coxph(Surv(FUduration.acti.ColorectalCancer.Mortality.ICD10, Incidental.acti.ColorectalCancer.Mortality.ICD10) ~ daylightduration5000.imputedPhot.3gp *Final_Alcohol_frequency_categories_FULL.2gp+age.acti+sex31+ethnic.white21000.2gp+townsend.deprivation.index189+assessment.centre54+Final_Education_FULL+Final_BMI_categories_FULL+Final_Healthy_diet_score_FULL+Final_Smoking_status_FULL+photoperiod+MVPA1005M400.Weekly.0.23+acc_sleep_dur_AD_mn.3gp+Family.history.cancer+start.time.of.wear90010.month+Chronotype,data = light.cancer110);summary(cox.daylightduration5000.imputedPhot.FullAdjusted.all)
table_object1 = interactionR(cox.daylightduration5000.imputedPhot.FullAdjusted.all, exposure_names = c("daylightduration5000.imputedPhot.3gp", "Final_Alcohol_frequency_categories_FULL.2gp"), ci.type = "delta", ci.level = 0.95, em = FALSE, recode = F);table_object1$dframe 
#1.1 IOindex.median.2gp———— GI incidence
cox.daylightduration5000.imputedPhot.FullAdjusted.all <- coxph(Surv(FUduration.acti.ColorectalCancer.HDC.ICD10, Incidental.acti.ColorectalCancer.HDC.ICD10) ~ daylightduration5000.imputedPhot.3gp *Final_Alcohol_frequency_categories_FULL.2gp+age.acti+sex31+ethnic.white21000.2gp+townsend.deprivation.index189+assessment.centre54+Final_Education_FULL+Final_BMI_categories_FULL+Final_Healthy_diet_score_FULL+Final_Smoking_status_FULL+photoperiod+MVPA1005M400.Weekly.0.23+acc_sleep_dur_AD_mn.3gp+Family.history.cancer+start.time.of.wear90010.month+Chronotype,data = light.cancer110);summary(cox.daylightduration5000.imputedPhot.FullAdjusted.all)
table_object2 = interactionR(cox.daylightduration5000.imputedPhot.FullAdjusted.all, exposure_names = c("daylightduration5000.imputedPhot.3gp", "Final_Alcohol_frequency_categories_FULL.2gp"), ci.type = "delta", ci.level = 0.95, em = FALSE, recode = F);table_object2$dframe 
table_object1$dframe$source <- "GI mortality"
table_object2$dframe$source <- "GI incidence"
merged_table <- rbind(table_object1$dframe, table_object2$dframe)
write.csv(merged_table, file = "interaction-Alcohol-ColorectalCancer-daylightduration5000.imputedPhot.csv", row.names = FALSE)

#5.depression: yes or no 
#light.cancer110$Depression.comorbidities.FINAL.2gp[light.cancer110$Depression.comorbidities.FINAL==1]<-0
#light.cancer110$Depression.comorbidities.FINAL.2gp[light.cancer110$Depression.comorbidities.FINAL==2]<-1

#1.1 IOindex.median.2gp———— GI mortality
cox.daylightduration5000.imputedPhot.FullAdjusted.all <- coxph(Surv(FUduration.acti.ColorectalCancer.Mortality.ICD10, Incidental.acti.ColorectalCancer.Mortality.ICD10) ~ daylightduration5000.imputedPhot.3gp *Depression.comorbidities.FINAL.2gp+age.acti+sex31+ethnic.white21000.2gp+townsend.deprivation.index189+assessment.centre54+Final_Education_FULL+Final_BMI_categories_FULL+Final_Healthy_diet_score_FULL+Final_Smoking_status_FULL+Final_Alcohol_frequency_categories_FULL+photoperiod+MVPA1005M400.Weekly.0.23+acc_sleep_dur_AD_mn.3gp+Family.history.cancer+start.time.of.wear90010.month+Chronotype,data = light.cancer110);summary(cox.daylightduration5000.imputedPhot.FullAdjusted.all)
table_object1 = interactionR(cox.daylightduration5000.imputedPhot.FullAdjusted.all, exposure_names = c("daylightduration5000.imputedPhot.3gp", "Depression.comorbidities.FINAL.2gp"), ci.type = "delta", ci.level = 0.95, em = FALSE, recode = F);table_object1$dframe 
#1.1 IOindex.median.2gp———— GI incidence
cox.daylightduration5000.imputedPhot.FullAdjusted.all <- coxph(Surv(FUduration.acti.ColorectalCancer.HDC.ICD10, Incidental.acti.ColorectalCancer.HDC.ICD10) ~ daylightduration5000.imputedPhot.3gp *Depression.comorbidities.FINAL.2gp+age.acti+sex31+ethnic.white21000.2gp+townsend.deprivation.index189+assessment.centre54+Final_Education_FULL+Final_BMI_categories_FULL+Final_Healthy_diet_score_FULL+Final_Smoking_status_FULL+Final_Alcohol_frequency_categories_FULL+photoperiod+MVPA1005M400.Weekly.0.23+acc_sleep_dur_AD_mn.3gp+Family.history.cancer+start.time.of.wear90010.month+Chronotype,data = light.cancer110);summary(cox.daylightduration5000.imputedPhot.FullAdjusted.all)
table_object2 = interactionR(cox.daylightduration5000.imputedPhot.FullAdjusted.all, exposure_names = c("daylightduration5000.imputedPhot.3gp", "Depression.comorbidities.FINAL.2gp"), ci.type = "delta", ci.level = 0.95, em = FALSE, recode = F);table_object2$dframe 
table_object1$dframe$source <- "GI mortality"
table_object2$dframe$source <- "GI incidence"
merged_table <- rbind(table_object1$dframe, table_object2$dframe)
write.csv(merged_table, file = "interaction-depression-ColorectalCancer-daylightduration5000.imputedPhot.csv", row.names = FALSE)

#6.Obesity
frq(light.cancer110$Final_BMI_categories_FULL)
#light.cancer110$Final_BMI_categories_FULL.2gp[light.cancer110$Final_BMI_categories_FULL<=2]<-0
#light.cancer110$Final_BMI_categories_FULL.2gp[light.cancer110$Final_BMI_categories_FULL>=3]<-1
#1.1 IOindex.median.2gp———— GI mortality
cox.daylightduration5000.imputedPhot.FullAdjusted.all <- coxph(Surv(FUduration.acti.ColorectalCancer.Mortality.ICD10, Incidental.acti.ColorectalCancer.Mortality.ICD10) ~ daylightduration5000.imputedPhot.3gp *Final_BMI_categories_FULL.2gp+age.acti+sex31+ethnic.white21000.2gp+townsend.deprivation.index189+assessment.centre54+Final_Education_FULL+Final_Healthy_diet_score_FULL+Final_Smoking_status_FULL+Final_Alcohol_frequency_categories_FULL+photoperiod+MVPA1005M400.Weekly.0.23+acc_sleep_dur_AD_mn.3gp+Family.history.cancer+start.time.of.wear90010.month+Chronotype,data = light.cancer110);summary(cox.daylightduration5000.imputedPhot.FullAdjusted.all)
table_object1 = interactionR(cox.daylightduration5000.imputedPhot.FullAdjusted.all, exposure_names = c("daylightduration5000.imputedPhot.3gp", "Final_BMI_categories_FULL.2gp"), ci.type = "delta", ci.level = 0.95, em = FALSE, recode = F);table_object1$dframe 
#1.1 IOindex.median.2gp———— GI incidence
cox.daylightduration5000.imputedPhot.FullAdjusted.all <- coxph(Surv(FUduration.acti.ColorectalCancer.HDC.ICD10, Incidental.acti.ColorectalCancer.HDC.ICD10) ~ daylightduration5000.imputedPhot.3gp *Final_BMI_categories_FULL.2gp+age.acti+sex31+ethnic.white21000.2gp+townsend.deprivation.index189+assessment.centre54+Final_Education_FULL+Final_Healthy_diet_score_FULL+Final_Smoking_status_FULL+Final_Alcohol_frequency_categories_FULL+photoperiod+MVPA1005M400.Weekly.0.23+acc_sleep_dur_AD_mn.3gp+Family.history.cancer+start.time.of.wear90010.month+Chronotype,data = light.cancer110);summary(cox.daylightduration5000.imputedPhot.FullAdjusted.all)
table_object2 = interactionR(cox.daylightduration5000.imputedPhot.FullAdjusted.all, exposure_names = c("daylightduration5000.imputedPhot.3gp", "Final_BMI_categories_FULL.2gp"), ci.type = "delta", ci.level = 0.95, em = FALSE, recode = F);table_object2$dframe 
table_object1$dframe$source <- "GI mortality"
table_object2$dframe$source <- "GI incidence"
merged_table <- rbind(table_object1$dframe, table_object2$dframe)
write.csv(merged_table, file = "interaction-obesity-ColorectalCancer-daylightduration5000.imputedPhot.csv", row.names = FALSE)



# timelines plot----------------------------------------------------------------
rm(list=ls() )
data.imputed <- read.csv("D:/Circadian/ukb crar mortality/data updated events/data.imputed.csv")

data.time <- read.csv("D:/Circadian/ukb crar cancer patients/data/ukb668959 20221206.csv")
data1 <- data.time[,c('eid', 'X53.0.0', 'X53.1.0', 'X53.2.0', 'X53.3.0', 'X90010.0.0')]
data.imputed.timelines <- merge(light.cancer110, data1, by.x='eid', by.y='eid', all.x=T, all.y=F)
data.imputed.timelines$X53.0.0 <- as.Date(data.imputed.timelines$X53.0.0)
data.imputed.timelines$X53.1.0 <- as.Date(data.imputed.timelines$X53.1.0)
data.imputed.timelines$X53.2.0 <- as.Date(data.imputed.timelines$X53.2.0)
data.imputed.timelines$X53.3.0 <- as.Date(data.imputed.timelines$X53.3.0)
data.imputed.timelines$X90010.0.0 <- as.Date(data.imputed.timelines$X90010.0.0)
nrow(data.imputed.timelines[!is.na(data.imputed.timelines$X53.0.0),])
nrow(data.imputed.timelines[!is.na(data.imputed.timelines$X53.1.0),])
nrow(data.imputed.timelines[!is.na(data.imputed.timelines$X53.2.0),])
nrow(data.imputed.timelines[!is.na(data.imputed.timelines$X53.3.0),])
library(lubridate)
data.imputed.timelines$interval0 <- as.numeric(difftime(data.imputed.timelines$X53.0.0, data.imputed.timelines$X90010.0.0, units = c("days")))/365.25
data.imputed.timelines$interval1 <- as.numeric(difftime(data.imputed.timelines$X53.1.0, data.imputed.timelines$X90010.0.0, units = c("days")))/365.25
data.imputed.timelines$interval2 <- as.numeric(difftime(data.imputed.timelines$X53.2.0, data.imputed.timelines$X90010.0.0, units = c("days")))/365.25
data.imputed.timelines$interval3 <- as.numeric(difftime(data.imputed.timelines$X53.3.0, data.imputed.timelines$X90010.0.0, units = c("days")))/365.25
summary(data.imputed.timelines$interval0)
summary(data.imputed.timelines$interval1)
summary(data.imputed.timelines$interval2)
summary(data.imputed.timelines$interval3)


write.csv(light.cancer.unimputed_unique, file = "light.cancer.unimputed_unique.csv", row.names = FALSE)
data.cancer.unimputed<-light.cancer.unimputed_unique

light.cancer.complete<-merge(light.cancer110,light.cancer.unimputed_unique, by= "eid", all.x = TRUE)

light.cancer1128<-read.csv("D:/light-cancer/light.cancer1128.csv")
colnames(light.cancer1128)
# 提取月份并转为数值型
light.cancer1128$start.time.of.wear90010.month <- as.numeric(sub(".*/([0-9]+?)/.*", "\\1", light.cancer1128$start.time.of.wear90010.x))

familyhistory.cancer<-read.csv("D:/light-cancer/familyhistory.cancer.csv")
light.cancer1128<-merge(light.cancer1128,familyhistory.cancer, by="eid",all.x = TRUE)
light.cancer1128<-merge(light.cancer1128,Chronotype, by="eid",all.x = TRUE)
eid_df <- light.cancer110["eid"]
light.cancer1128<-merge(eid_df,light.cancer1128, by="eid")
# 添加每行缺失值计数
light.cancer1128$na_count <- apply(light.cancer1128, 1, function(x) sum(is.na(x)))

# 按 eid 和缺失值数量排序（缺失越少越靠前）
light.cancer1128_sorted <- light.cancer1128[order(light.cancer1128$eid, light.cancer1128$na_count), ]

# 保留每个 eid 的第一条（即最完整）记录
light.cancer1128_dedup <- light.cancer1128_sorted[!duplicated(light.cancer1128_sorted$eid), ]

# 删除临时列
light.cancer1128_dedup$na_count <- NULL

# 将结果赋回原数据框（可选）
light.cancer1128 <- light.cancer1128_dedup



colnames(light.cancer1128)
#Suppl. 缺失数据的图
library(VIM)
light.cancer1128 <-light.cancer1128[,c('age.acti', 
                                       'sex31', 
                                       'ethnic.white21000.2gp', 
                                       'townsend.deprivation.index189', 
                                       'assessment.centre54', 
                                       'Final_Education_FULL', 
                                       'Final_BMI_categories_FULL',
                                       'Final_Healthy_diet_score_FULL',  
                                       'Final_Alcohol_frequency_categories_FULL',
                                       'Final_Smoking_status_FULL', 
                                       'start.time.of.wear90010.month',
                                       'photoperiod', 
                                       'Chronotype',
                                       'MVPA1005M400.Weekly.0.23', 
                                       'acc_sleep_eff_AD_mn', 
                                       'Family.history.cancer.y')]
library(VIM)
mice_plot <- aggr(light.cancer1128, col=c('#3fb1e3','red'),
                  labels=names(data), 
                  numbers=T, sortVars=F,
                  cex.axis=0.2,
                  gap=3, ylab=c("Missing data","Pattern"))

mice_plot <- aggr(light.cancer1128, col=c('#3fb1e3','red'),
                  labels=names(data), 
                  numbers=T, sortVars=F,
                  prop = c(TRUE, FALSE),
                  cex.axis=0.2,
                  gap=3, ylab=c("Missing data","Pattern"))

pdf("missing_plot.pdf", width = 12, height = 8)
aggr(res, col=c('navyblue','red'), numbers=TRUE, sortVars=TRUE, 
     labels=names(res), cex.axis=.7, gap=3, ylab=c("Missing data","Pattern"))
dev.off()





# HP assumption testing ---------------------------------------------------
colnames(light.cancer110)
library(survival)
library(ggplot2)
library(dplyr)
library(rms)
library(survminer)
light.cancer110$daylightAverage.imputedPhot<- as.numeric(light.cancer110$daylightAverage.imputedPhot)
light.cancer110$daylightduration5000.imputedPhot<- as.numeric(light.cancer110$daylightduration5000.imputedPhot)
light.cancer110$age.acti <- as.numeric(light.cancer110$age.acti)
light.cancer110$sex31 <- as.numeric(light.cancer110$sex31)
light.cancer110$ethnic.white21000.2gp <- as.numeric(light.cancer110$ethnic.white21000.2gp)
light.cancer110$townsend.deprivation.index189 <- as.numeric(light.cancer110$townsend.deprivation.index189)
light.cancer110$assessment.centre54 <- factor(light.cancer110$assessment.centre54)
light.cancer110$Final_Education_FULL <- as.numeric(light.cancer110$Final_Education_FULL)
light.cancer110$Final_BMI_categories_FULL <- as.numeric(light.cancer110$Final_BMI_categories_FULL)
light.cancer110$start.time.of.wear90010.season <- factor(light.cancer110$start.time.of.wear90010.season)
light.cancer110$Final_Healthy_diet_score_FULL <- as.numeric(light.cancer110$Final_Healthy_diet_score_FULL)
light.cancer110$Final_Smoking_status_FULL <- as.numeric(light.cancer110$Final_Smoking_status_FULL)
light.cancer110$Final_Alcohol_frequency_categories_FULL <- as.numeric(light.cancer110$Final_Alcohol_frequency_categories_FULL)
light.cancer110$MVPA1005M400.Weekly.0.23 <- as.numeric(light.cancer110$MVPA1005M400.Weekly.0.23)
light.cancer110$photoperiod <- as.numeric(light.cancer110$ photoperiod)
light.cancer110$Family.history.cancer <- as.numeric(light.cancer110$Family.history.cancer)
light.cancer110$acc_sleep_midp_AD_mn <- as.numeric(light.cancer110$acc_sleep_midp_AD_mn)
light.cancer110$acc_sleep_eff_AD_mn <- as.numeric(light.cancer110$acc_sleep_eff_AD_mn)
light.cancer110$acc_sleep_dur_AD_mn <- as.numeric(light.cancer110$acc_sleep_dur_AD_mn)

data<-light.cancer110
data <- data %>%
  group_by(age.acti, sex31) %>%
  mutate(median_daylightAverage = median(daylightAverage.imputedPhot, na.rm = TRUE)) %>%
  ungroup() 
data <- data %>%
  mutate(daylightAverage.imputedPhot.50per.AgesexSpecific = ifelse(daylightAverage.imputedPhot <= median_daylightAverage, 0, 1))
data <- data %>%
  select(-median_daylightAverage)

data <- data %>%
  group_by(age.acti, sex31) %>%
  mutate(median_daylightduration5000 = median(daylightduration5000.imputedPhot, na.rm = TRUE)) %>%
  ungroup() 
data <- data %>%
  mutate(daylightduration5000.imputedPhot.50per.AgesexSpecific = ifelse(daylightduration5000.imputedPhot <= median_daylightduration5000, 0, 1))
data <- data %>%
  select(-median_daylightduration5000)
print(data)

data.imputed1<-data
#1.GI incidence 

#时间改单位为年
data.imputed1$FUduration.acti.Gastrointestinal.HDC.ICD10.death.Year<- data.imputed1$FUduration.acti.Gastrointestinal.HDC.ICD10/365.25
#cox
cox.daylightduration5000.imputedPhot <- coxph(Surv(FUduration.acti.Gastrointestinal.HDC.ICD10.death.Year, Incidental.acti.Gastrointestinal.HDC.ICD10) ~  daylightduration5000.imputedPhot.50per.AgesexSpecific+age.acti+sex31+ethnic.white21000.2gp+townsend.deprivation.index189+assessment.centre54+Final_Education_FULL+Final_Healthy_diet_score_FULL+Final_Smoking_status_FULL+Final_Alcohol_frequency_categories_FULL+photoperiod+MVPA1005M400.Weekly.0.23+acc_sleep_dur_AD_mn.3gp+Family.history.cancer, data = data.imputed1)
# PH testing Proportional Hazards P values
cox.zph(cox.daylightduration5000.imputedPhot)
# Displays a graph of the scaled Schoenfeld residuals, along with a smooth curve using ggplot2. Wrapper around plot.cox.zph. schoenfeld residuals.
zph1 <- cox.zph(cox.daylightduration5000.imputedPhot)
ggcoxzph(zph1, 
         var = 1,
         font.main = 10,
         resid = TRUE,
         se = TRUE,
         nsmo = 40,
         point.col = "cyan3",
         point.size = 1,
         point.shape = 19,
         point.alpha = 0.8,
         caption = NULL,
         ggtheme = theme_survminer())
#write.csv(light.cancer110, "light.cancer110.csv", row.names = FALSE)
# Survival curve 
light.cancer110$FUduration.acti.Gastrointestinal.Mortality.ICD10.Years<- light.cancer110$FUduration.acti.Gastrointestinal.Mortality.ICD10/365.25
light.cancer110$FUduration.acti.Gastrointestinal.HDC.ICD10.Years<- light.cancer110$FUduration.acti.Gastrointestinal.HDC.ICD10/365.25

light.cancer110$FUduration.acti.ColorectalCancer.Mortality.ICD10.Years<- light.cancer110$FUduration.acti.ColorectalCancer.Mortality.ICD10/365.25
light.cancer110$FUduration.acti.ColorectalCancer.HDC.ICD10.Years<- light.cancer110$FUduration.acti.ColorectalCancer.HDC.ICD10/365.25

light.cancer110$FUduration.acti.Pancreas.Mortality.ICD10.Years<- light.cancer110$FUduration.acti.Pancreas.Mortality.ICD10/365.25
light.cancer110$FUduration.acti.Pancreas.HDC.ICD10.Years<- light.cancer110$FUduration.acti.Pancreas.HDC.ICD10/365.25

# 加载必要的库
library(survival)
library(survminer)
library(dplyr)

# 复制数据集
data <- light.cancer110

# 按照 80% vs 20% 分组
threshold <- quantile(data$daylightAverage.imputedPhot, 0.8, na.rm = TRUE)  # 80% 分位数
data <- data %>%
  mutate(daylight_group = ifelse(daylightAverage.imputedPhot > threshold, "High (Top 20%)", "Low (Bottom 80%)"))

# 确保时间单位为年
data$FUduration.acti.Gastrointestinal.Mortality.ICD10.death.Year <- data$FUduration.acti.Gastrointestinal.Mortality.ICD10 / 365.25

# 创建生存对象
surv_obj <- Surv(time = data$FUduration.acti.Gastrointestinal.Mortality.ICD10.death.Year,
                 event = data$Incidental.acti.Gastrointestinal.Mortality.ICD10)

# Kaplan-Meier 生存分析
fit <- survfit(surv_obj ~ daylight_group, data = data)

# 绘制生存曲线
ggsurvplot(fit,
           data = data,
           conf.int = TRUE,          # 显示置信区间
           pval = TRUE,              # 显示P值
           risk.table = TRUE,        # 显示风险表
           risk.table.col = "strata",# 颜色按分组显示
           ggtheme = theme_minimal(),# 使用简洁主题
           xlab = "Follow-up Time (Years)", 
           ylab = "Survival Probability", 
           title = "Kaplan-Meier Survival Curve \n (by Daylight Exposure)",
           legend.title = "Daylight Exposure",
           legend.labs = c("Low (Bottom 80%)", "High (Top 20%)"))  # 分组标签


# 加载必要的库
library(survival)
library(survminer)
library(dplyr)

# 复制数据集
data <- light.cancer110

# 按照 80% vs 20% 分组
threshold <- quantile(data$daylightduration5000.imputedPhot, 0.8, na.rm = TRUE)  # 80% 分位数
data <- data %>%
  mutate(daylight_group = ifelse(daylightduration5000.imputedPhot > threshold, "High (Top 20%)", "Low (Bottom 80%)"))

# 确保时间单位为年
data$FUduration.acti.Gastrointestinal.Mortality.ICD10.death.Year <- data$FUduration.acti.Gastrointestinal.Mortality.ICD10 / 365.25

# 创建生存对象
surv_obj <- Surv(time = data$FUduration.acti.Gastrointestinal.Mortality.ICD10.death.Year,
                 event = data$Incidental.acti.Gastrointestinal.Mortality.ICD10)

# Kaplan-Meier 生存分析（用于计算累计风险）
fit <- survfit(surv_obj ~ daylight_group, data = data)

# 绘制累计风险曲线
p <- ggsurvplot(fit,
                data = data,
                fun = "cumhaz",        # 这里选择累积风险函数
                conf.int = TRUE,        # 显示置信区间
                pval = TRUE,            # 显示P值
                risk.table = FALSE,      # **去掉风险表**
                ggtheme = theme_classic(), # **去掉背景框**
                xlab = "Follow-up Time (Years)", 
                ylab = "Cumulative Hazard", 
                title = "Cumulative Hazard Curve \n (by Daylight Exposure)",
                legend.title = "Daylight Exposure",
                legend.labs = c("Low (Bottom 80%)", "High (Top 20%)"),
                palette = c("cyan3", "red"),  # 指定Low和High的颜色
                size = 0.5,            # **调整曲线宽度**
                censor = FALSE)        # **去掉删失点**

# **修改Y轴范围**
p$plot <- p$plot + ylim(0, 0.015) + 
  theme(
    panel.border = element_blank(),  # **去掉边框**
    panel.grid = element_blank(),    # **去掉网格线**
    axis.line = element_line(size = 0.6),  # **保持坐标轴**
    axis.ticks = element_line(size = 0.6),  # **保持刻度**
    axis.title.x = element_text(size = 14),  # **横坐标标题字体及大小**
    axis.text.y = element_text(size = 14)   # **横坐标文本字体及大小**
     )

# 显示最终图形
print(p)


# 复制数据集
data <- light.cancer110

# 按照 80% vs 20% 分组
threshold <- quantile(data$daylightduration5000.imputedPhot, 0.8, na.rm = TRUE)  # 80% 分位数
data <- data %>%
  mutate(daylight_group = ifelse(daylightduration5000.imputedPhot > threshold, "High (Top 20%)", "Low (Bottom 80%)"))

# 确保时间单位为年
data$FUduration.acti.Pancreas.HDC.ICD10.death.Year <- data$FUduration.acti.Pancreas.HDC.ICD10 / 365.25

# 创建生存对象
surv_obj <- Surv(time = data$FUduration.acti.Pancreas.HDC.ICD10.death.Year,
                 event = data$Incidental.acti.Pancreas.HDC.ICD10)

# Kaplan-Meier 生存分析（用于计算累计风险）
fit <- survfit(surv_obj ~ daylight_group, data = data)

# 绘制累计风险曲线
p <- ggsurvplot(fit,
                data = data,
                fun = "cumhaz",        # 这里选择累积风险函数
                conf.int = TRUE,        # 显示置信区间
                pval = TRUE,            # 显示P值
                risk.table = FALSE,      # **去掉风险表**
                ggtheme = theme_classic(), # **去掉背景框**
                xlab = "Follow-up Time (Years)", 
                ylab = "Cumulative Hazard", 
                title = "Cumulative Hazard Curve \n (by Daylight Exposure)",
                legend.title = "Daylight Exposure",
                legend.labs = c("Low (Bottom 80%)", "High (Top 20%)"),
                palette = c("cyan3", "red"),  # 指定Low和High的颜色
                size = 0.5,            # **调整曲线宽度**
                censor = FALSE)        # **去掉删失点**

# **修改Y轴范围**
p$plot <- p$plot + ylim(0, 0.005) + 
  theme(
    panel.border = element_blank(),  # **去掉边框**
    panel.grid = element_blank(),    # **去掉网格线**
    axis.line = element_line(size = 0.6),  # **保持坐标轴**
    axis.ticks = element_line(size = 0.6),  # **保持刻度**
    axis.title.x = element_text(size = 14),  # **横坐标标题字体及大小**
    axis.text.y = element_text(size = 14)   # **横坐标文本字体及大小**
  )

# 显示最终图形
print(p)


sum(data$FUduration.acti.Gastrointestinal.Mortality.ICD10.death.Year)
library(sjmisc)
frq(light.cancer110$daylightAverage.imputedPhot.2gp)

colnames(light.cancer110)
library(dplyr)

mean_age <- light.cancer110 %>%
  filter(daylightAverage.imputedPhot.2gp == 1) %>%
  summarise(mean_age = mean(age.acti, na.rm = TRUE)) %>%
  pull(mean_age)

print(mean_age)

library(dplyr)

result <- light.cancer110 %>%
  filter(daylightAverage.imputedPhot.2gp == 1) %>%
  summarise(
   frq (sex31)
  )

print(result)

# XBoost  
#GI cancer mortality and ranking of the covariates. 
install.packages("dplyr")
library(xgboost)
library(survival)
library(mice)
library(SHAPforxgboost)
library(ggplot2)
library(data.table)
library(here)
library(dplyr)
data.imputed<-read.csv("D:/Circadian/ukb crar mortality/data updated events/data.imputed.csv")
data.guohua0124<-read.csv("D:/Circadian/ukb crar mortality/data updated events/data.guohua0124.csv")
data<- merge(data.imputed, data.guohua0124 ,by.x = 'eid', by.y = 'eid', all.x = T, all.y = F)
#write.csv(data,file = "data.csv")
light.cancer110 <- read.csv("D:/light-cancer/light.cancer110.csv")
data<-light.cancer110 
data <- data %>%
  group_by(age.acti, sex31) %>%
  mutate(q80 = quantile(daylightAverage.imputedPhot, 0.8, na.rm = TRUE)) %>%
  ungroup()
data <- data %>%
  mutate(daylightAverage.imputedPhot.80per.AgesexSpecific = ifelse(daylightAverage.imputedPhot > q80, 1, 0))

data <- data %>%
  group_by(age.acti, sex31) %>%
  mutate(q80 = quantile(daylightduration5000.imputedPhot, 0.8, na.rm = TRUE)) %>%
  ungroup()
data <- data %>%
  mutate(daylightduration5000.imputedPhot.80per.AgesexSpecific = ifelse(daylightduration5000.imputedPhot > q80, 1, 0))

data <- data %>%
  group_by(age.acti, sex31) %>%
  mutate(q80 = quantile(Final_BMI_categories_FULL, 0.8, na.rm = TRUE)) %>%
  ungroup()
data <- data %>%
  mutate(Final_BMI_categories_FULL.80per.AgesexSpecific = ifelse(Final_BMI_categories_FULL > q80, 1, 0))

data <- data %>%
  group_by(age.acti, sex31) %>%
  mutate(q80 = quantile(Final_Healthy_diet_score_FULL, 0.8, na.rm = TRUE)) %>%
  ungroup()
data <- data %>%
  mutate(Final_Healthy_diet_score_FULL.80per.AgesexSpecific = ifelse(Final_Healthy_diet_score_FULL > q80, 1, 0))

data <- data %>%
  group_by(age.acti, sex31) %>%
  mutate(q80 = quantile(Final_Smoking_status_FULL, 0.8, na.rm = TRUE)) %>%
  ungroup()
data <- data %>%
  mutate(Final_Smoking_status_FULL.80per.AgesexSpecific = ifelse(Final_Smoking_status_FULL > q80, 1, 0))

data <- data %>%
  group_by(age.acti, sex31) %>%
  mutate(q80 = quantile(Final_Alcohol_frequency_categories_FULL, 0.8, na.rm = TRUE)) %>%
  ungroup()
data <- data %>%
  mutate(Final_Alcohol_frequency_categories_FULL.80per.AgesexSpecific = ifelse(Final_Alcohol_frequency_categories_FULL > q80, 1, 0))

data <- data %>%
  group_by(age.acti, sex31) %>%
  mutate(q80 = quantile(Depression.comorbidities.FINAL, 0.8, na.rm = TRUE)) %>%
  ungroup()
data <- data %>%
  mutate(Depression.comorbidities.FINAL.80per.AgesexSpecific = ifelse(Depression.comorbidities.FINAL > q80, 1, 0))

data <- data %>%
  group_by(age.acti, sex31) %>%
  mutate(q80 = quantile(acc_sleep_dur_AD_mn, 0.8, na.rm = TRUE)) %>%
  ungroup()
data <- data %>%
  mutate(acc_sleep_dur_AD_mn.80per.AgesexSpecific = ifelse(acc_sleep_dur_AD_mn > q80, 1, 0))

data <- data %>%
  group_by(age.acti, sex31) %>%
  mutate(q80 = quantile(acc_sleep_eff_AD_mn, 0.8, na.rm = TRUE)) %>%
  ungroup()
data <- data %>%
  mutate(acc_sleep_eff_AD_mn.80per.AgesexSpecific = ifelse(acc_sleep_eff_AD_mn > q80, 1, 0))

data <- data %>%
  group_by(age.acti, sex31) %>%
  mutate(q80 = quantile(Family.history.cancer, 0.8, na.rm = TRUE)) %>%
  ungroup()
data <- data %>%
  mutate(Family.history.cancer.80per.AgesexSpecific = ifelse(Family.history.cancer > q80, 1, 0))

data <- data %>%
  group_by(age.acti, sex31) %>%
  mutate(q80 = quantile(photoperiod, 0.8, na.rm = TRUE)) %>%
  ungroup()
data <- data %>%
  mutate(photoperiod.80per.AgesexSpecific = ifelse(photoperiod > q80, 1, 0))

data <- data %>%
  group_by(age.acti, sex31) %>%
  mutate(q80 = quantile(MVPA1005M400.Weekly.0.23, 0.8, na.rm = TRUE)) %>%
  ungroup()
data <- data %>%
  mutate(MVPA1005M400.Weekly.0.23.80per.AgesexSpecific = ifelse(MVPA1005M400.Weekly.0.23 > q80, 1, 0))

data <- data %>%
  group_by(age.acti, sex31) %>%
  mutate(q80 = quantile(urbanicity, 0.8, na.rm = TRUE)) %>%
  ungroup()
data <- data %>%
  mutate(urbanicity.80per.AgesexSpecific = ifelse(urbanicity > q80, 1, 0))
colnames(data.guohua0124)

datasleepduration <- data.guohua0124 %>%
  select(eid, 
         acc_sleep_dur_AD_mn.20perShort.AgesexSpecific, 
         acc_sleep_dur_AD_mn.20perLong.AgesexSpecific)
datasleep<-merge(data, datasleepduration, by.x='eid', by.y='eid', all.x=T, all.y=F)

data<-datasleep

colnames(data)
col_list <- c('daylightAverage.imputedPhot.80per.AgesexSpecific', 'age.acti', 'sex31', 'daylightduration5000.imputedPhot.80per.AgesexSpecific',
              'Final_BMI_categories_FULL.80per.AgesexSpecific',
              'Final_Healthy_diet_score_FULL.80per.AgesexSpecific', 'Final_Smoking_status_FULL.80per.AgesexSpecific',
              'Final_Alcohol_frequency_categories_FULL.80per.AgesexSpecific', 'Depression.comorbidities.FINAL.80per.AgesexSpecific',
              'acc_sleep_dur_AD_mn.20perShort.AgesexSpecific','acc_sleep_dur_AD_mn.20perLong.AgesexSpecific','acc_sleep_eff_AD_mn.80per.AgesexSpecific',
              'Family.history.cancer.80per.AgesexSpecific',
              'MVPA1005M400.Weekly.0.23.80per.AgesexSpecific')

x_list <- c('Lower daylightAverage.imputedPhot','Age','Sex','Lower daylightduration5000.imputedPhot',
            'Lower BMI',
            'Lower health diet score','Lower smoking stutus',
            'Lower alcohol consumption','No depression',
            'Shorter sleep duration', 'Longer sleep duration','Lower sleep efficiency',
            'No Family history of cancer',
            'Lower MVPA')

selected_list <- c('Lower daylightAverage.imputedPhot','Age','Sex','Lower daylightduration5000.imputedPhot',
                   'Lower BMI',
                   'Lower health diet score','Lower smoking stutus',
                   'Lower alcohol consumption','No depression',
                   'Shorter sleep duration', 'Longer sleep duration','Lower sleep efficiency',
                   'No Family history of cancer',
                   'Lower MVPA')

y_list <- c('FUduration.acti.Gastrointestinal.Mortality.ICD10','Incidental.acti.Gastrointestinal.Mortality.ICD10')
df <- data[, col_list]
colnames(df) <- x_list

for (col in colnames(df)) {
  if (length(df[, col][is.na(df[, col])]) > 0) {
    print(c(col, length(df[, col][is.na(df[, col])]), round(length(df[, col][is.na(df[, col])]) / dim(df)[1], 4) * 100))
  }
}
imp <- mice(data.frame('A' = df$`Shorter sleep duration`, 'B' = df$`Longer sleep duration`), 
            seed = 1233, method = c('logreg', 'logreg'))
completed_data <- complete(imp)
df[, c('Shorter sleep duration', 'Longer sleep duration')] <- completed_data
df$`Shorter sleep duration` <- ifelse(is.na(df$`Shorter sleep duration`), 0, df$`Shorter sleep duration`)
df$`Longer sleep duration` <- ifelse(is.na(df$`Longer sleep duration`), 0, df$`Longer sleep duration`)
df <- cbind(df, data[, y_list])
df <- na.omit(df)
row.names(df) <- NULL
df_x <- as.matrix(df[x_list])
df_y <- as.matrix(ifelse(df[, y_list[2]] == 1, df[, y_list[1]], -df[, y_list[1]]))
param_list <- list(objective = "survival:cox", 
                   eta = 0.02, max_depth = 10,
                   gamma = 0.01, subsample = 0.95)
cv_results <- xgb.cv(
  params = param_list,
  data = df_x,
  label = df_y,
  nfold = 10,
  nrounds = 1000,
  early_stopping_rounds = 10,
  maximize = FALSE,
  verbose = 0
)
best_nrounds <- cv_results$best_iteration
model <- xgboost::xgboost(
  data = df_x,
  label = df_y,
  params = param_list,
  nrounds = best_nrounds,
  verbose = FALSE,
  nthread = parallel::detectCores() - 1
)
name <- strsplit(y_list[2], '\\.')[[1]]
name <- paste(name[3], '_', name[4], sep = '')
xgb_imp <- xgb.importance(model = model)
xgb_imp <- xgb_imp[which(xgb_imp$Feature %in% selected_list),]
xgb_imp$Feature <- factor(xgb_imp$Feature,
                          levels = unique(xgb_imp$Feature[order(xgb_imp$Gain)]), ordered = TRUE)
library(ggplot2)
p1 <- ggplot(xgb_imp, aes(x = Feature, y = Gain)) + 
  geom_bar(stat = "identity", fill = '#4169E1') + 
  coord_flip() + scale_x_discrete(limits = levels(xgb_imp[["Feature"]])) + 
  theme_bw() + theme(axis.title.x = element_text(size = 10)) + 
  labs(x = element_blank(), y = "Feature importance") +
  ggtitle(name) + theme(plot.title = element_text(hjust = 0.5, size = 10))
ggsave(plot = p1, filename = paste("./res_figure/", name, '_imp.jpeg', sep = ''),
       width = 8, height = 6, dpi = 800)
shap_values <- shap.values(xgb_model = model, X_train = df_x)
shap_long <- shap.prep(shap_contrib = shap_values$shap_score, X_train = df_x)
for (i in x_list) {
  if (!(i %in% selected_list)) {
    levels(shap_long$variable)[levels(shap_long$variable) == i] <- NA
  }
}
shap_long <- shap_long[c(which(shap_long$variable %in% selected_list)),]
p2 <- shap.plot.summary(shap_long, dilute = 20, max_color_bound = '#4169E1', kind = 'bar') +
  ggtitle(name) + theme(plot.title = element_text(hjust = 0.5, size = 10))
ggsave(plot = p2, filename = paste("./res_figure/", name, '_bar.jpeg', sep = ''),
       width = 8, height = 6, dpi = 800)
p3 <- shap.plot.summary(shap_long, dilute = 20, min_color_bound = '#4169E1', max_color_bound = '#FF3E96', kind = 'sina') +
  ggtitle(name) + theme(plot.title = element_text(hjust = 0.5, size = 10))
ggsave(plot = p3, filename = paste("./res_figure/", name, '_sina.jpeg', sep = ''),
       width = 8, height = 6, dpi = 800)


# 1. 转换和计算 SHAP 值
shap_long_heatmap <- melt(as.matrix(shap_long))
colnames(shap_long_heatmap) <- c("Sample", "Variable", "SHAP_value")
shap_long_heatmap$SHAP_value <- as.numeric(shap_long_heatmap$SHAP_value)

# 2. 按变量的重要性（绝对SHAP值平均）排序，并添加排名
variable_importance <- shap_long_heatmap %>%
  group_by(Variable) %>%
  summarise(mean_abs_shap = mean(abs(SHAP_value), na.rm = TRUE)) %>%
  arrange(desc(mean_abs_shap)) %>%
  mutate(Variable_rank = row_number())

# 将 Variable 转为因子（为了后续合并）
variable_importance$Variable <- factor(variable_importance$Variable, levels = variable_importance$Variable)

# 3. 合并排名信息
shap_long_heatmap <- left_join(shap_long_heatmap, variable_importance, by = "Variable")

# 4. 绘图：横坐标为 SHAP 值，纵坐标为变量排名
p4 <- ggplot(shap_long_heatmap, aes(x = SHAP_value, y = Variable_rank)) +
  geom_jitter(alpha = 0.5, width = 0, height = 0.2, color = "#377EB8") +
  geom_violin(aes(group = Variable_rank), fill = "#E41A1C", alpha = 0.3) +
  scale_y_reverse(breaks = variable_importance$Variable_rank, labels = variable_importance$Variable) +  # 反转坐标，重要的变量在上
  theme_minimal(base_size = 12) +
  theme(
    axis.text.y = element_text(size = 8, face = "bold"),
    axis.text.x = element_text(size = 10),
    axis.title = element_text(size = 12),
    panel.grid = element_blank(),
    plot.title = element_text(hjust = 0.5, size = 14, face = "bold")
  ) +
  xlab("SHAP value") +
  ylab("Variable (ranked)") +
  ggtitle(paste0("SHAP Value by Variable Rank - ", name))

# 5. 保存图
ggsave(plot = p4, filename = paste0("./res_figure/", name, "_shap_ranking_plot.jpeg"),
       width = 10, height = 8, dpi = 800)
# 1. 转换和排序
shap_long_heatmap <- melt(as.matrix(shap_long))
colnames(shap_long_heatmap) <- c("Sample", "Variable", "SHAP_value")
shap_long_heatmap$SHAP_value <- as.numeric(shap_long_heatmap$SHAP_value)

# 2. 按变量的重要性排序（可选）
variable_order <- shap_long_heatmap %>%
  group_by(Variable) %>%
  summarise(mean_abs_shap = mean(abs(SHAP_value), na.rm = TRUE)) %>%
  arrange(desc(mean_abs_shap)) %>%
  pull(Variable)

shap_long_heatmap$Variable <- factor(shap_long_heatmap$Variable, levels = variable_order)

# 3. （可选）增加 Sample 分组，比如说你有个 group 信息
# 假设你有一个 data.frame 叫 sample_info
# sample_info <- data.frame(Sample = unique(shap_long_heatmap$Sample),
#                            Group = c(rep("Case", 50), rep("Control", 50)))
# shap_long_heatmap <- left_join(shap_long_heatmap, sample_info, by = "Sample")

# 4. 画热图
p4 <- ggplot(shap_long_heatmap, aes(x = Variable, y = Sample, fill = SHAP_value)) +
  geom_tile(color = "white") +
  scale_fill_gradient2(low = "#377EB8", mid = "white", high = "#E41A1C", midpoint = 0) +
  theme_minimal(base_size = 12) +
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1, size = 8, face = "bold"),
    axis.text.y = element_blank(),  # 不画y轴名字，清爽一点
    axis.title = element_blank(),
    panel.grid = element_blank(),
    legend.title = element_text(size = 10),
    legend.text = element_text(size = 8),
    plot.title = element_text(hjust = 0.5, size = 12, face = "bold")
  ) +
  ggtitle(paste0("SHAP Heatmap - ", name))

# 如果有 Sample 分组，可以按照 Group 排序样本
# p4 <- p4 + facet_grid(Group ~ ., scales = "free_y", space = "free_y")

# 5. 保存图片
ggsave(plot = p4, filename = paste0("./res_figure/", name, "_heatmap.jpeg"),
       width = 12, height = 8, dpi = 800)


str(shap_long)

head(shap_long)
library(data.table)
library(ggplot2)
library(reshape2)

library(data.table)
library(ggplot2)

# 只取需要的三列
shap_long_heatmap <- shap_long[, .(Sample = ID, Variable = variable, SHAP_value = value)]

# 计算每个变量的 |SHAP| 均值
shap_importance <- shap_long_heatmap[, .(mean_abs_shap = mean(abs(SHAP_value))), by = Variable]

# 按均值排序
shap_importance <- shap_importance[order(-mean_abs_shap)]

# 把 Variable 转为 factor，按均值顺序排序（很关键）
shap_long_heatmap[, Variable := factor(Variable, levels = shap_importance$Variable)]

# 画热图
p4 <- ggplot(shap_long_heatmap, aes(x = Variable, y = Sample, fill = SHAP_value)) +
  geom_tile(color = "white") +
  scale_fill_gradient2(low = "#4169E1", mid = "white", high = "#FF3E96", midpoint = 0) +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1, size = 7),
        axis.text.y = element_blank(),
        axis.title = element_blank(),
        legend.title = element_text(size = 8),
        legend.text = element_text(size = 6)) +
  ggtitle(paste0("SHAP Heatmap - ", name)) +
  theme(plot.title = element_text(hjust = 0.5, size = 10))

# 保存
ggsave(plot = p4, filename = paste("./res_figure/", name, '_heatmap.jpeg', sep = ''),
       width = 10, height = 6, dpi = 800)
library(rms)
library(tidyverse)
library(lubridate)
library(cowplot)
library(ggsci)
library(ggpubr)
library(survival)
library(survminer)
library(plyr)
library(Rmisc)
library(scales)
library(ggplot2)
#1. daylightAverage.imputedPhot
summary(data$daylightAverage.imputedPhot)
histogram(data$daylightAverage.imputedPhot)
library(psych) 
describe(data$daylightAverage.imputedPhot)
hist(data$daylightAverage.imputedPhot, freq=T, col = "gray",  ylim = c(0,400), xlim = c(0, 5000), breaks = 1000)
library(ggplot2)
ggplot(data, aes(daylightAverage.imputedPhot))+
  geom_histogram(binwidth = 0.01, fill="gray50")
describe(data$daylightAverage.imputedPhot)
daylightAverage.imputedPhot.medianCutoff <- quantile(data$daylightAverage.imputedPhot,c(0.80))
daylightAverage.imputedPhot.medianCutoff
dd <-datadist(data)
options(datadist='dd')
dd$limits$daylightAverage.imputedPhot[2] <- daylightAverage.imputedPhot.medianCutoff
fit.agesex <- cph(Surv(FUduration.acti.Gastrointestinal.Mortality.ICD10, Incidental.acti.Gastrointestinal.Mortality.ICD10) ~ rcs(daylightAverage.imputedPhot,4) + age.acti + sex31, data=data)
HR.agesex <-Predict(fit.agesex, daylightAverage.imputedPhot, fun=exp, ref.zero = TRUE)
fit.agesexOthers <- cph(Surv(FUduration.acti.Gastrointestinal.Mortality.ICD10, Incidental.acti.Gastrointestinal.Mortality.ICD10) ~ rcs(daylightAverage.imputedPhot,4) 
                        +age.acti
                        +sex31
                        +ethnic.white21000.2gp
                        +townsend.deprivation.index189
                        +assessment.centre54
                        +Final_Education_FULL
                        +Final_BMI_categories_FULL
                        +Final_Healthy_diet_score_FULL
                        +Final_Smoking_status_FULL
                        +Final_Alcohol_frequency_categories_FULL
                        +photoperiod
                        +MVPA1005M400.Weekly.0.23
                        +acc_sleep_dur_AD_mn.3gp
                        +Family.history.cancer
                        ,data=data)
#linear and nonlinear
HR.agesexOthers <-Predict(fit.agesexOthers, daylightAverage.imputedPhot, fun=exp, ref.zero = TRUE)
ggplot()+geom_line(data=HR.agesex,aes(daylightAverage.imputedPhot, yhat, linetype=" "), linewidth=1)+
  geom_line(data = HR.agesexOthers,aes(daylightAverage.imputedPhot, yhat,linetype = ""), linewidth=1)+
  theme(legend.title = element_text(size =16, face="bold"),legend.direction = "vertical",
        legend.position=c(0.5, 0.9), text = element_text(size =12)) + 
  scale_linetype_manual(name="", breaks=c(" ",""), values=c("dashed","solid"))+
  geom_ribbon(data = HR.agesexOthers, aes(daylightAverage.imputedPhot, ymin = lower, ymax = upper),alpha = 0.5,fill="#ADB6B6FF")+
  labs(x="daylightAverage.imputedPhot",y="HR for all-cause mortality")+
  scale_x_continuous(limits = c(0, 4000), breaks=c(0,1000,2000,3000,4000))+geom_hline(yintercept=1,linetype=1,linewidth=1,colour="gray50")+
  scale_y_continuous(limits = c(0.5, 2),breaks = c(0.5, 1.0, 1.5,2.0))+
  # geom_histogram(data=acti.ICD.merge.RAselected,aes(daylightAverage.imputedPhot,rescale(..density..,c(0,1.8))),fill="#ADB6B6FF",col="black",alpha=0.3)+
  theme_pubr(base_size = 18,legend=c(0.6, 1))+
  geom_vline(aes(xintercept=daylightAverage.imputedPhot.medianCutoff ), colour = "red", linetype = 14, size = 1)
anova(fit.agesexOthers)

colnames(light.cancer110)

mean(light.cancer110$age.acti)
sd(light.cancer110$age.acti)
frq(light.cancer110$assessment.centre54)
IQR_value <- IQR(light.cancer110$townsend.deprivation.index189, na.rm = TRUE)
print(IQR_value)
frq(light.cancer110$Final_Healthy_diet_score_FULL)
mean(light.cancer110$Final_Healthy_diet_score_FULL)
sd(light.cancer110$Final_Healthy_diet_score_FULL)
frq(light.cancer110$Final_Smoking_status_FULL)

frq(light.cancer110$Final_Alcohol_frequency_categories_FULL)
median(light.cancer110$MVPA1005M400.Weekly.0.23)
sd(light.cancer110$MVPA1005M400.Weekly.0.23)

median(light.cancer110$acc_sleep_dur_AD_mn)
sd(light.cancer110$acc_sleep_dur_AD_mn)

frq(light.cancer110$Family.history.cancer)

# 计算 80% 和 20% 分位数的阈值
quantiles <- quantile(light.cancer110$daylightAverage.imputedPhot, probs = c(0.8, 0.2), na.rm = TRUE)
low_threshold <- quantiles[1]   # 80% 分位数
high_threshold <- quantiles[2]  # 20% 分位数

# 按照阈值划分数据
group_low  <- light.cancer110[light.cancer110$daylightAverage.imputedPhot <= low_threshold, ]
group_high <- light.cancer110[light.cancer110$daylightAverage.imputedPhot >= high_threshold, ]

# 需要计算的变量
vars <- c("townsend.deprivation.index189", "Final_Healthy_diet_score_FULL", 
          "acc_sleep_dur_AD_mn", "photoperiod", "MVPA1005M400.Weekly.0.23")

# 计算每组中各变量的中值（Median）、标准差（SD）和四分位距（IQR）
summary_stats <- function(data, variables) {
  sapply(variables, function(var) {
    median_value <- median(data[[var]], na.rm = TRUE)
    sd_value <- sd(data[[var]], na.rm = TRUE)
    iqr_value <- IQR(data[[var]], na.rm = TRUE)
    c(Median = median_value, SD = sd_value, IQR = iqr_value)
  })
}

# 计算低光照组和高光照组的统计量
low_stats <- summary_stats(group_low, vars)
high_stats <- summary_stats(group_high, vars)

# 输出结果
print("Low Light Exposure Group (≤ 80% 分位数) Stats:")
print(low_stats)

print("High Light Exposure Group (≥ 20% 分位数) Stats:")
print(high_stats)
light.cancer110 <- read.csv("D:/light-cancer/light.cancer110.csv")


library(dplyr)

# 计算 80% 分位点
cutoff <- quantile(light.cancer110$daylightAverage.imputedPhot, 0.8, na.rm = TRUE)

# 创建分组变量（Low: 前80%，High: 后20%）
light.cancer110 <- light.cancer110 %>%
  mutate(daylight_group = ifelse(daylightAverage.imputedPhot <= cutoff, "Low 80%", "High 20%"))

# 计算每组的平均值、中位数和 IQR
summary_stats <- light.cancer110 %>%
  group_by(daylight_group) %>%
  summarise(
    Mean = mean(daylightAverage.imputedPhot, na.rm = TRUE),
    Median = median(daylightAverage.imputedPhot, na.rm = TRUE),
    IQR = IQR(daylightAverage.imputedPhot, na.rm = TRUE)
  )

# 查看结果
print(summary_stats)

light.cancer110 %>%
  group_by(daylight_group) %>%
  summarise(
    mean = mean(daylightAverage.imputedPhot, na.rm = TRUE),
    median = median(daylightAverage.imputedPhot, na.rm = TRUE),
    IQR = IQR(daylightAverage.imputedPhot, na.rm = TRUE),
    sd = sd(daylightAverage.imputedPhot, na.rm = TRUE),
    n = n()
  )
library(ggplot2)

# 根据 cutoff 将数据分为两组
light.cancer110$cutoff_group <- ifelse(light.cancer110$daylightAverage.imputedPhot > cutoff, "High", "Low")

# 计算每组的数量
table(light.cancer110$cutoff_group)

# 计算各变量在两组中的平均值和标准差
library(dplyr)

# 计算并保存结果
summary_stats <- light.cancer110 %>%
  group_by(cutoff_group) %>%
  summarise(
    photoperiod_mean = mean(photoperiod, na.rm = TRUE),
    photoperiod_sd = sd(photoperiod, na.rm = TRUE),
    MVPA1005M400.Weekly.0.23_mean = mean(MVPA1005M400.Weekly.0.23, na.rm = TRUE),
    MVPA1005M400.Weekly.0.23_sd = sd(MVPA1005M400.Weekly.0.23, na.rm = TRUE),
    acc_sleep_dur_AD_mn_mean = mean(acc_sleep_dur_AD_mn, na.rm = TRUE),
    acc_sleep_dur_AD_mn_sd = sd(acc_sleep_dur_AD_mn, na.rm = TRUE),
    Final_Healthy_diet_score_FULL_mean = mean(Final_Healthy_diet_score_FULL, na.rm = TRUE),
    Final_Healthy_diet_score_FULL_sd = sd(Final_Healthy_diet_score_FULL, na.rm = TRUE),
    age.acti_mean = mean(age.acti, na.rm = TRUE),
    age.acti_sd = sd(age.acti, na.rm = TRUE),
    townsend.deprivation.index189_median = median(townsend.deprivation.index189, na.rm = TRUE),
    townsend.deprivation.index189_iqr = IQR(townsend.deprivation.index189, na.rm = TRUE)
  )

# 保存结果为CSV文件
write.csv(summary_stats, "summary_stats_light_cancer110.mean.csv", row.names = FALSE)

# 确认保存位置
getwd()  # 确保你知道文件保存的路径

colnames(light.cancer110)

ggplot(light.cancer110, aes(x = daylightAverage.imputedPhot, fill = daylight_group)) +
  geom_histogram(aes(y = ..density..), bins = 30, alpha = 0.5, position = "identity") +
  geom_density(alpha = 0.7) +
  facet_wrap(~ daylight_group, scales = "free") +
  labs(title = "Distribution of Daylight Exposure by Group", x = "Daylight (imputedPhot)", y = "Density") +
  theme_minimal()

# Low 80%
shapiro.test(light.cancer110$daylightAverage.imputedPhot[light.cancer110$daylight_group == "Low 80%"])

# High 20%
shapiro.test(light.cancer110$daylightAverage.imputedPhot[light.cancer110$daylight_group == "High 20%"])

# 使用 t.test() 函数自动计算 95% CI
t_test_result <- t.test(light.cancer110$age.acti)
t_test_result$conf.int
summary(light.cancer110$age.acti)
colnames(light.cancer110)
age.acti
+sex31
+ethnic.white21000.2gp
+townsend.deprivation.index189
+assessment.centre54
+Final_Education_FULL
+Final_BMI_categories_FULL
+Final_Healthy_diet_score_FULL
+Final_Smoking_status_FULL
+Final_Alcohol_frequency_categories_FULL
+start.time.of.wear90010.month
+photoperiod
+MVPA1005M400.Weekly.0.23
+acc_sleep_dur_AD_mn.3gp
+Family.history.cancer
+Chronotype



# 计算相关矩阵
cor_matrix <- cor(light.cancer110[, c(
                                      "age.acti",
                                      "sex31",
                                      "ethnic.white21000.2gp",
                                      "townsend.deprivation.index189" ,
                                      "assessment.centre54",
                                      "Final_Education_FULL",
                                      "Final_BMI_categories_FULL",
                                      "Final_Healthy_diet_score_FULL",
                                      "Final_Alcohol_frequency_categories_FULL" ,
                                      "Final_Smoking_status_FULL",
                                      "start.time.of.wear90010.month",
                                      "photoperiod",
                                      "Chronotype",
                                      "MVPA1005M400.Weekly.0.23",
                                      "acc_sleep_eff_AD_mn", 
                                      "Family.history.cancer"  
                                      )],
                  use = "complete.obs")

print(cor_matrix)

# 加载必要的库
library(ggplot2)
library(reshape2)

# 计算相关矩阵
cor_matrix <- cor(light.cancer110[, c(
  "age.acti",
  "sex31",
  "ethnic.white21000.2gp",
  "townsend.deprivation.index189" ,
  "assessment.centre54",
  "Final_Education_FULL",
  "Final_BMI_categories_FULL",
  "Final_Healthy_diet_score_FULL",
  "Final_Alcohol_frequency_categories_FULL" ,
  "Final_Smoking_status_FULL",
  "start.time.of.wear90010.month",
  "photoperiod",
  "Chronotype",
  "MVPA1005M400.Weekly.0.23",
  "acc_sleep_eff_AD_mn", 
  "Family.history.cancer"   
)],
use = "complete.obs")

# 确保横纵坐标顺序一致
cor_matrix <- cor_matrix[rownames(cor_matrix), colnames(cor_matrix)]

# 创建一个空白矩阵，只保留左下角
cor_matrix[upper.tri(cor_matrix, diag = FALSE)] <- NA

# 将相关矩阵转换为数据框
cor_melt <- melt(cor_matrix, na.rm = FALSE)

# 绘制相关矩阵热图（左下角有颜色，右侧空白）
ggplot(cor_melt, aes(Var2, Var1, fill = value)) +
  geom_tile(color = "white") +
  scale_fill_gradient2(low = "#6D9EC1", high = "#E46726", mid = "white", 
                       midpoint = 0, limit = c(-1, 1), space = "Lab", 
                       na.value = "transparent", name = "Correlation") +
  geom_text(aes(label = ifelse(!is.na(value), round(value, 2), "")), 
            color = "black", size = 3) +
  theme_minimal() +
  theme(
    axis.text.x = element_text(angle = 45, vjust = 1, hjust = 1),
    axis.text.y = element_text(size = 10),
    axis.title = element_blank(),
    panel.grid = element_blank(),
    legend.position = "right",
    plot.title = element_text(hjust = 0.5, size = 16, face = "bold")
  ) +
  ggtitle("Correlation Matrix (Left-Filled)")

# 如果想保存为高分辨率图片
ggsave("correlation_matrix_left_filled.png", width = 10, height = 8, dpi = 300)

# 先选中你想要的列
selected_data <- light.cancer110[, c(
  "age.acti",
  "sex31",
  "ethnic.white21000.2gp",
  "townsend.deprivation.index189" ,
  "assessment.centre54",
  "Final_Education_FULL",
  "Final_BMI_categories_FULL",
  "Final_Healthy_diet_score_FULL",
  "Final_Alcohol_frequency_categories_FULL" ,
  "Final_Smoking_status_FULL",
  "start.time.of.wear90010.month",
  "photoperiod",
  "Chronotype",
  "MVPA1005M400.Weekly.0.23",
  "acc_sleep_eff_AD_mn", 
  "Family.history.cancer" 
)]

# 筛选数值型变量
numeric_data <- selected_data[sapply(selected_data, is.numeric)]

# 计算相关矩阵
cor_matrix <- cor(numeric_data, use = "complete.obs")



# 加载必要包
library(survival)
library(rms)
library(psych)
library(ggplot2)
library(ggpubr)

# 数据探索（可选）
colnames(light.cancer110)
summary(light.cancer110$daylightAverage.imputedPhot)
hist(light.cancer110$daylightAverage.imputedPhot, freq=TRUE, col="gray", ylim=c(0,1000), xlim=c(0,1), breaks=100)
describe(light.cancer110$daylightAverage.imputedPhot)

# ggplot 画直方图（可选）
ggplot(light.cancer110, aes(daylightAverage.imputedPhot)) +
  geom_histogram(binwidth = 0.01, fill = "gray50")

# 获取最小值作为参考点
daylightAverage.imputedPhot.minCutoff <- min(light.cancer110$daylightAverage.imputedPhot, na.rm = TRUE)

# 设置 datadist
dd <- datadist(light.cancer110)
dd$limits$daylightAverage.imputedPhot[2] <- daylightAverage.imputedPhot.minCutoff
options(datadist = 'dd')

# 年龄 + 性别 模型
fit.agesex <- cph(Surv(FUduration.acti.BreastCancer.HDC.ICD10,
                       Incidental.acti.BreastCancer.HDC.ICD10) ~ 
                    rcs(daylightAverage.imputedPhot, 4) + age.acti + sex31,
                  data = light.cancer110, x = TRUE, y = TRUE, surv = TRUE)

HR.agesex <- Predict(fit.agesex, daylightAverage.imputedPhot, fun = exp, ref.zero = TRUE)

# 全协变量模型
fit.agesexOthers <- cph(Surv(FUduration.acti.BreastCancer.HDC.ICD10,
                             Incidental.acti.BreastCancer.HDC.ICD10) ~ 
                          rcs(daylightAverage.imputedPhot, 4) +
                          age.acti +
                          sex31 +
                          ethnic.white21000.2gp +
                          townsend.deprivation.index189 +
                          assessment.centre54 +
                          Final_Education_FULL +
                          Final_BMI_categories_FULL +
                          Final_Healthy_diet_score_FULL +
                          Final_Smoking_status_FULL +
                          Final_Alcohol_frequency_categories_FULL +
                          start.time.of.wear90010.month +
                          photoperiod +
                          MVPA1005M400.Weekly.0.23 +
                          acc_sleep_dur_AD_mn.3gp +
                          Family.history.cancer,
                        data = light.cancer110, x = TRUE, y = TRUE, surv = TRUE)

HR.agesexOthers <- Predict(fit.agesexOthers, daylightAverage.imputedPhot, fun = exp, ref.zero = TRUE)

# 画图
ggplot() +
  geom_line(data = HR.agesex, aes(daylightAverage.imputedPhot, yhat, linetype = "Age + Sex"), linewidth = 1) +
  geom_line(data = HR.agesexOthers, aes(daylightAverage.imputedPhot, yhat, linetype = "Full model"), linewidth = 1) +
  geom_ribbon(data = HR.agesexOthers, aes(daylightAverage.imputedPhot, ymin = lower, ymax = upper), 
              alpha = 0.5, fill = "#ADB6B6FF") +
  geom_vline(aes(xintercept = daylightAverage.imputedPhot.minCutoff), colour = "red", linetype = 14, size = 1) +
  geom_hline(yintercept = 1, linetype = 1, linewidth = 1, colour = "gray50") +
  scale_linetype_manual(name = "Model", values = c("Age + Sex" = "dashed", "Full model" = "solid")) +
  labs(x = "Daylight Average (imputedPhot)", y = "Hazard Ratio (HR) for Breast Cancer Mortality") +
  scale_x_continuous(limits = c(0, 4000), breaks = seq(0, 4000, by = 1000)) +
  scale_y_continuous(limits = c(0.5, 1.5), breaks = c(0.5, 1.0, 1.5)) +
  theme_pubr(base_size = 18, legend = c(0.6, 1)) +
  theme(legend.title = element_text(size = 16, face = "bold"),
        legend.direction = "vertical",
        legend.position = c(0.5, 0.9),
        text = element_text(size = 12))

# 可选：查看模型非线性显著性
anova(fit.agesexOthers)

data %>%
  group_by(daylight_group) %>%
  summarise(
    mean = mean(start.time.of.wear90010.month, na.rm = TRUE),
    sd = sd(start.time.of.wear90010.month, na.rm = TRUE),
    median = median(start.time.of.wear90010.month, na.rm = TRUE),
    Q1 = quantile(start.time.of.wear90010.month, 0.25, na.rm = TRUE),
    Q3 = quantile(start.time.of.wear90010.month, 0.75, na.rm = TRUE),
    IQR = IQR(start.time.of.wear90010.month, na.rm = TRUE),
    n = sum(!is.na(start.time.of.wear90010.month))
  )



