library(GGally)
library(ggplot2)
library(dplyr)

data<-risk_factors_cervical_cancer
names(risk_factors_cervical_cancer)

#changingthe data types
data$`First sexual intercourse`<-as.numeric(data$`First sexual intercourse`)
data$`Number of sexual partners`<-as.numeric(data$`Number of sexual partners`)
data$`Num of pregnancies`<-as.numeric(data$`Num of pregnancies`)
data$`Smokes (years)`<-as.numeric(data$`Smokes (years)`)
data$`Smokes (packs/year)`<-as.numeric(data$`Smokes (packs/year)`)
data$`Hormonal Contraceptives (years)`<-as.numeric(data$`Hormonal Contraceptives (years)`)
data$`IUD (years)`<-as.numeric(data$`IUD (years)`)
data$`STDs (number)`<-as.numeric(data$`STDs (number)`)
data$`STDs: Time since first diagnosis`<-as.numeric(data$`STDs: Time since first diagnosis`)
data$`STDs: Time since last diagnosis`<-as.numeric(data$`STDs: Time since last diagnosis`)
data$Biopsy <- as.factor(data$Biopsy)

summary(data)

######################################################################
#target variables distribution table
tikslai <- c("Hinselmann", "Schiller", "Citology", "Biopsy")

data[tikslai] <- lapply(data[tikslai], function(x) as.numeric(as.character(x)))

n_teigiami <- colSums(data[tikslai], na.rm = TRUE)
proc <- round(n_teigiami / nrow(data) * 100, 2)

data.frame(n_teigiami, proc)

#########################################################################
#selecting only numerical variables for convient use
numeric_vars<-select(data,
                        "Age"  ,  
                        "Number of sexual partners"      ,   
                        "First sexual intercourse"  ,        
                        "Num of pregnancies" ,               
                        "Smokes (years)"   ,                 
                        "Smokes (packs/year)"      ,                 
                        "Hormonal Contraceptives (years)"     ,                         
                        "IUD (years)"   ,                                              
                        "STDs (number)"   , Biopsy  )

#i exclude the biopsy from the graphs, but leave it for the class visualization by colour
data_for_plot <- numeric_vars %>%
  select(-Biopsy) %>%
  mutate(Cancer = data$Biopsy)

data_for_plot$Cancer <- as.factor(data_for_plot$Cancer)

levels(data_for_plot$Cancer)

#matrix of scatter plots
p <- ggpairs(
  data_for_plot,
  columns = 1:(ncol(data_for_plot) - 1),
  mapping = aes(color = Cancer),
  diag = list(continuous = wrap("barDiag", alpha = 0.6)),
  upper = list(continuous = wrap("points", alpha = 0.6)),
  lower = list(continuous = wrap("points", alpha = 0.6)),
  labeller = label_wrap_gen(width = 12)
)
p <- p +
  theme_minimal(base_size = 14) +
  scale_color_manual(values = c("0" = "steelblue1", "1" = "brown")) +
  scale_fill_manual(values = c("0" = "steelblue1", "1" = "brown")) +
  theme_minimal() +
  theme(
    plot.title = element_text(color = "black", size = 13, face = "bold"),
    legend.position = "right"
  ) 
print(p)

#ggsave("scatter_matrix2.png", p, width = 12, height = 10, dpi = 300)

###########################################################################

library(corrplot)

#this time i exclude the binary biopsy variable as i conduct the correlation analysis
numeric_vars<-select(data,
                     "Age"  ,  
                     "Number of sexual partners"      ,   
                     "First sexual intercourse"  ,        
                     "Num of pregnancies" ,               
                     "Smokes (years)"   ,                 
                     "Smokes (packs/year)"      ,                 
                     "Hormonal Contraceptives (years)"     ,                         
                     "IUD (years)"   ,                                              
                     "STDs (number)"   )

#visualization of correlation matrix
cor_mat <- cor(numeric_vars, use = "pairwise.complete.obs")
round(cor_mat, 2)
spalvos <- colorRampPalette(c("blue", "white", "red"))(200)
#png("corrplot.png", width = 3000, height = 2600, res = 300)
corrplot(cor_mat, method = "color", type = "upper",
         col = spalvos,
         addCoef.col = "black", number.cex = 0.9,
         tl.col = "black", tl.srt = 45, tl.cex = 0.9,
         cl.cex = 1.1)
dev.off()
############################################################################

#now i analyse binary variables distribution
names(data)
#selection of binary variables
bin <- c("Smokes", "Hormonal Contraceptives", "IUD", "STDs",
         "STDs:HPV", "STDs:HIV",  "STDs:condylomatosis" ,              
         "STDs:cervical condylomatosis",       "STDs:vaginal condylomatosis",       
         "STDs:vulvo-perineal condylomatosis", "STDs:syphilis"   ,                  
         "STDs:pelvic inflammatory disease",   "STDs:genital herpes"  ,             
        "STDs:molluscum contagiosum"    ,     "STDs:AIDS"  ,                       
                                "STDs:Hepatitis B" 
  )
#i treat them as numeric only for this task of creating a distribution table
data[bin] <- lapply(data[bin], function(x) as.numeric(as.character(x)))


colSums(data[bin], na.rm = TRUE)

#distribution by biopsy result
t(aggregate(data[bin], by = list(Biopsy = data$Biopsy),
            FUN = sum, na.rm = TRUE))

#creating a table
lentele <- data.frame(
  n_sveikos = colSums(data[data$Biopsy == 0, bin], na.rm = TRUE),
  n_sergancios = colSums(data[data$Biopsy == 1, bin], na.rm = TRUE)
)

#calculating percentages
lentele$proc_sveikos <- round(
  lentele$n_sveikos / sum(data$Biopsy == 0) * 100, 1
)

lentele$proc_sergancios <- round(
  lentele$n_sergancios / sum(data$Biopsy == 1) * 100, 1
)

lentele
####################################################################
#missing value analysis by patient

kintamieji <- c("Age", "Number of sexual partners", "First sexual intercourse",
                "Num of pregnancies", "Smokes", "Smokes (years)",
                "Smokes (packs/year)", "Hormonal Contraceptives",
                "Hormonal Contraceptives (years)", "IUD", "IUD (years)",
                "STDs", "STDs (number)", "STDs:condylomatosis",
                "STDs:vulvo-perineal condylomatosis", "STDs:HIV")

d <- data[, c(kintamieji, "Biopsy")]
d[] <- lapply(d, function(x) as.numeric(as.character(x)))

#percentages by patient
trukumas <- rowMeans(is.na(d[kintamieji])) * 100

#we create a table for counts and percentage of NA in each intervals
table(cut(trukumas, breaks = c(-1, 0, 10, 30, 50, 100)))
table(Biopsy = d$Biopsy, Trukumas_virs_30 = trukumas > 30)

trukumas <- rowMeans(is.na(d[kintamieji])) * 100

grupes <- cut(trukumas,
              breaks = c(-Inf, 0, 10, 30, 50, 100),
              labels = c("0", "(0, 10]", "(10, 30]", "(30, 50]", "> 50"))

n <- table(grupes)
n_biopsy <- table(grupes, d$Biopsy)[, "1"]

lentele <- data.frame(
  n           = as.numeric(n),
  proc        = round(as.numeric(n) / nrow(d) * 100, 1),
  n_biopsy    = as.numeric(n_biopsy),
  proc_biopsy = round(as.numeric(n_biopsy) / as.numeric(n) * 100, 1),
  row.names   = names(n)
)

lentele

#we exclude patients that have more than 30 percent of missing values
d2 <- d[trukumas <= 30, ]

library(mice)

str(d2)
#changing data types for the rest of binary variables

d2$Biopsy <- as.factor(d2$Biopsy)
d2$Smokes <- as.factor(d2$Smokes)
d2$`Hormonal Contraceptives` <- as.factor(d2$`Hormonal Contraceptives`)
d2$IUD <- as.factor(d2$IUD)
d2$STDs <- as.factor(d2$STDs)
d2$`STDs:condylomatosis` <- as.factor(d2$`STDs:condylomatosis`)
d2$`STDs:vulvo-perineal condylomatosis` <- as.factor(d2$`STDs:vulvo-perineal condylomatosis`)
d2$`STDs:HIV` <- as.factor(d2$`STDs:HIV`)

#we ckeck the automatically selected imputation methods
metodai <- make.method(d2)

metodai

sapply(d2, class)

#we divide variables by data class
binary_vars <- c(
  "Smokes",
  "Hormonal Contraceptives",
  "IUD",
  "STDs",
  "STDs:condylomatosis",
  "STDs:vulvo-perineal condylomatosis",
  "STDs:HIV"
)

#we decide to select imputation methods by their data types and not to use automatically
#chosen ones
metodai[binary_vars] <- "logreg"

#no imputation for target variable
metodai["Biopsy"] <- ""

metodai

#data imputation with mice
imp <- mice(
  d2,
  m = 20,
  maxit = 20,
  method = metodai,
  seed = 123
)

#we selected only one data set as using 20 of them would be computationally heavy
d_imp <- complete(imp, 1)
##########################################################################
#we know check the data for outliers

tolydus <- c("Age", "Number of sexual partners", "First sexual intercourse",
             "Num of pregnancies", "Smokes (years)", "Smokes (packs/year)",
             "Hormonal Contraceptives (years)", "IUD (years)", "STDs (number)")

d[tolydus] <- lapply(d[tolydus], function(x) as.numeric(as.character(x)))

par(mfrow = c(3, 3))
for (v in tolydus) {
  boxplot(d[[v]], main = v, col = "steelblue1", cex.main = 1.3)
}
par(mfrow = c(1, 1))

par(mfrow = c(3, 3))
for (v in tolydus) {
  boxplot(d[[v]] ~ d$Biopsy, main = v,
          xlab = "", ylab = "",
          col = c("steelblue1", "brown"), cex.main = 1.3)
}
par(mfrow = c(1, 1))


###########################################################################
#we conduct the pca analysis


skaitiniai <- c("Age", "Number of sexual partners", "First sexual intercourse",
                "Num of pregnancies", "Smokes (years)",
                "Smokes (packs/year)", 
                "Hormonal Contraceptives (years)",  "IUD (years)",
                "STDs (number)")

d_pca <- scale(d_imp[, skaitiniai])

pca <- prcomp(
  d_pca,
  center = FALSE,
  scale. = FALSE
)

summary(pca)

eigenvalues <- pca$sdev^2
eigenvalues 

round(pca$rotation, 3)


plot(pca, type = "l") 
##########################################################################

library(caret)

#we split our dataset into train and test and ensure constant rate of events
set.seed(42)
idx <- createDataPartition(d_imp$Biopsy, p = 0.8, list = FALSE)
train <- d_imp[idx, ]
test  <- d_imp[-idx, ]

table(train$Biopsy)
table(test$Biopsy)

##########################################################################
#univariate logistic regression


kint <- c("Age", "Number of sexual partners", "First sexual intercourse",
          "Num of pregnancies", "Smokes", "Smokes (years)", "Smokes (packs/year)",
          "Hormonal Contraceptives", "Hormonal Contraceptives (years)",
          "IUD", "IUD (years)", "STDs", "STDs (number)",
          "STDs:condylomatosis", "STDs:vulvo-perineal condylomatosis", "STDs:HIV")

rez <- data.frame()

for (v in kint) {
  f <- as.formula(paste0("Biopsy ~ `", v, "`"))
  m <- glm(f, data = train, family = binomial)
  b  <- coef(m)[2]
  ci <- confint.default(m)[2, ]
  rez <- rbind(rez, data.frame(
    Kintamasis = v,
    OR   = round(exp(b), 2),
    Zemas = round(exp(ci[1]), 2),
    Auksts = round(exp(ci[2]), 2),
    p    = round(summary(m)$coefficients[2, 4], 3)
  ))
}

rez[order(rez$p), ]

rez$p_holm <- p.adjust(rez$p, method = "holm")
rez$p_bh   <- p.adjust(rez$p, method = "BH")
rez[order(rez$p), ]


############################################################################
#multivariate logistic regression
library(pROC)
train$Biopsy_f <- factor(train$Biopsy, levels = c(1, 0), labels = c("Yes", "No"))

#cross validation
ctrl <- trainControl(method = "repeatedcv", number = 5, repeats = 5,
                     classProbs = TRUE, savePredictions = "final",
                     summaryFunction = twoClassSummary)

set.seed(42)
m_cv <- train(Biopsy_f ~ Age + `Hormonal Contraceptives (years)` +
                `Smokes (years)` + `STDs (number)` + `STDs:HIV`,
              data = train, method = "glm", family = binomial,
              trControl = ctrl, metric = "ROC")

m_cv   

roc_cv <- roc(m_cv$pred$obs, m_cv$pred$Yes, levels = c("No", "Yes"), quiet = TRUE)

#the optimal threshold selection by youden
slenkstis <- coords(roc_cv, "best", best.method = "youden",
                    ret = "threshold")$threshold[1]
slenkstis

#performance analysis on test set
prob_test <- predict(m_cv, newdata = test, type = "prob")$Yes
pred <- ifelse(prob_test > slenkstis, 1, 0)


#confusion matrix
cm<-confusionMatrix(factor(pred, levels = c(1, 0)),
                factor(test$Biopsy, levels = c(1, 0)),
                positive = "1")

#the rest of performance metrics
cm$byClass[c("Sensitivity", "Specificity", "Precision", "F1")]
cm$overall["Accuracy"]

#auc
roc_test <- roc(test$Biopsy, prob_test, levels = c(0, 1), direction = "<", quiet = TRUE)
auc(roc_test)
ci.auc(roc_test)

#final table of performance metrics of logistic regression
metrikos <- data.frame(
  Metrika = c("General accuracy", "Recall (Sensitivity)", "Specificity",
              "Precision", "F1 measure", "AUROC"),
  Reiksme = round(c(cm$overall["Accuracy"],
                    cm$byClass["Sensitivity"],
                    cm$byClass["Specificity"],
                    cm$byClass["Precision"],
                    cm$byClass["F1"],
                    as.numeric(auc(roc_test))), 3)
)
metrikos

#######################################################
#ann 

#cross validation
ctrl <- trainControl(method = "repeatedcv", number = 5, repeats = 5,
                     classProbs = TRUE, savePredictions = "final",
                     summaryFunction = twoClassSummary)

#different hyperparameters
grid <- expand.grid(size  = c(1, 2, 3, 4, 5),
                    decay = c(0, 0.001, 0.01, 0.1, 0.5, 1, 2))

set.seed(42)
m_nn <- train(Biopsy_f ~ Age + `Hormonal Contraceptives (years)` +
                `Smokes (years)` + `STDs (number)` + `STDs:HIV`,
              data = train, method = "nnet",
              preProcess = c("center", "scale"),
              tuneGrid = grid, trControl = ctrl, metric = "ROC",
              trace = FALSE, maxit = 500)

m_nn 
m_nn$bestTune

roc_nn <- roc(m_nn$pred$obs, m_nn$pred$Yes,
              levels = c("No", "Yes"), direction = "<", quiet = TRUE)

res <- m_nn$results

#we make a table of auc by different hyperparameters
tab_auc <- with(res, tapply(ROC,   list(size, decay), mean))
tab_sd  <- with(res, tapply(ROCSD, list(size, decay), mean))

round(tab_auc, 3)
round(tab_sd, 3)

#optimal threshold

roc_nn <- roc(
  m_nn$pred$obs,
  m_nn$pred$Yes,
  levels = c("No", "Yes"),
  direction = "<",
  quiet = TRUE
)
slenkstis <- coords(roc_nn, "best", best.method = "youden",
                    ret = "threshold")$threshold[1]
slenkstis

#prediction on test set

prob_test <- predict(m_nn, newdata = test, type = "prob")$Yes
pred <- ifelse(prob_test > slenkstis, 1, 0)

cm2<-confusionMatrix(factor(pred, levels = c(1, 0)),
                factor(test$Biopsy, levels = c(1, 0)),
                positive = "1")
cm2$byClass["F1"]
cm2$byClass["Precision"]


roc_test <- roc(test$Biopsy, prob_test, levels = c(0, 1), direction = "<", quiet = TRUE)
auc(roc_test)
ci.auc(roc_test)

#################################################################
#roc curves

prob_A <- predict(m_cv, newdata = test, type = "prob")$Yes
prob_b <- predict(m_nn, newdata = test, type = "prob")$Yes

roc_A <- roc(test$Biopsy, prob_A, levels = c(0, 1), direction = "<", quiet = TRUE)
roc_B <- roc(test$Biopsy, prob_b, levels = c(0, 1), direction = "<", quiet = TRUE)

#AUC 
auc_A <- as.numeric(auc(roc_A))
auc_B <- as.numeric(auc(roc_B))

#AUC confidence intervals
ci_A <- ci.auc(roc_A, method = "delong")
ci_B <- ci.auc(roc_B, method = "delong")

ci_A
ci_B

#plotting roc curves
plot(
  1 - roc_A$specificities,
  roc_A$sensitivities,
  type = "s",
  col = "blue",
  lwd = 2,
  xlim = c(0, 1),
  ylim = c(0, 1),
  xaxs = "i",
  yaxs = "i",
  xlab = "1 - Specificity",
  ylab = "Sensitivity",
  main = "ROC curves",
  xaxt = "n"
)

axis(1, at = seq(0, 1, by = 0.2))

lines(
  1 - roc_B$specificities,
  roc_B$sensitivities,
  type = "s",
  col = "green",
  lwd = 2
)

abline(a = 0, b = 1, lty = 2, col = "gray")

legend(
  x = 0.3,
  y = 0.35,
  xjust = 0,
  legend = c(
    paste0("Logistic regression: AUC = ", round(auc_A, 3),
           " (", round(ci_A[1], 3), "–", round(ci_A[3], 3), ")"),
    paste0("Neural network: AUC = ", round(auc_B, 3),
           " (", round(ci_B[1], 3), "–", round(ci_B[3], 3), ")")
  ),
  col = c("blue", "green"),
  lwd = 2,
  bty = "n",
  cex = 0.8,
  xpd = TRUE
)