library(haven)
library(Hmisc)
library(writexl)
library(psych)
library(ggplot2)
library(pastecs)
library(summarytools)
library(dplyr)
library(forcats)

GSS2024 <- read_sav("C:/Users/Denisa/Desktop/an 2/regresie logistica/gss/GSS2024.sav")
#GSS2024 <- read.csv("C:/Users/Denisa/Desktop/an 2/regresie logistica/gss/GSS2024.csv")

#tema: Influența factorilor socio-demografici, religioși și politici 
#asupra atitudinii fata de avort
#selectam doar variabilele necesare pt analiza
bd<-subset(GSS2024,select=c(abany,abrape,abhlth,abpoor,absingle,abdefect,abnomore,age,sex,educ,income,marital,childs,reliten,attend,polviews,ballot))

class(bd)
dim(bd)
sapply(bd,class)

#schimbare clase variabile
cols <- c('abany','abrape','abhlth','abpoor','absingle','abdefect','abnomore','income','marital','sex','reliten','attend','polviews','ballot') 
bd[cols] <- lapply(bd[cols], as.factor)
cols2 <- c('childs','age','educ')
bd[cols2] <- lapply(bd[cols2], as.numeric)
sapply(bd,class)
#schimbarea claselor variabilelor pentru ca R să trateze corect variabilele categoriale ca factori și cele cantitative ca numerice, 
#permitand analize statistice și grafice adecvate fiecarui tip de date.

#nr de NA uri
sum(is.na(bd))

#eliminare NAs
complete.cases(bd)
bd[complete.cases(bd),]
na.omit(bd)
bd<-na.omit(bd)

write_xlsx(bd, "C:/Users/Denisa/Desktop/an 2/regresie logistica/gss/bd.xlsx")

#discretizare variabila Age in 3 categorii
bd$age_group3 <- cut(bd$age, 
                      breaks = c(0,30,55,Inf), 
                      labels = c("Tineri", "Adulti", "Varstnici"))
table(bd$age_group3)
#am impartit varstele in etape majore de viata pentru a observa diferente intre generatii

#discretizare variabila Age in 5 categorii
bd$age_group5 <- cut(bd$age,
                       breaks = c(0, 20, 30, 50, 65, Inf),
                       labels = c("Adolescent", "Tineri", "Adult", "Maturi", "Seniori"))
table(bd$age_group5)
#am facut o segmentare mai detaliata pentru analize sociologice mai fine

#discretizare variabila Age binomiala - 2 categorii
bd$ageb <- cut(bd$age,
                    breaks=c(0, 55, Inf),
                    labels=c("Adulti", "Varstinici"))
table(bd$ageb)
#am simplificat variabila pentru comparatii intre populatia activa si cea aflata la varsta pensionarii
#praguri care corespund etapelor socio-demografice uzuale din populatie, pentru ca analiza sa surprinda diferentele de atitudine intre generatii si faze ale vietii

#plot ABANY si AGE
ggplot(bd, aes(x = age, fill = abany)) +
  geom_bar(position = "stack") +            
  labs(y = "Număr cazuri")

ggplot(bd, aes(x = age, fill = factor(abany))) +
  geom_histogram(binwidth = 5, position = "stack", color = "black") +
  labs(x = "Vârsta respondentului", y = "Număr cazuri", fill = "Abany") +
  theme_minimal()

#plot ABANY si CHILDS
ggplot(bd, aes(x = childs, fill = abany)) +
  geom_bar(position = "stack") +            
  labs(y = "Număr cazuri")

ggplot(bd, aes(x = childs, fill = factor(abany))) +
  geom_histogram(binwidth = 5, position = "stack", color = "black") +
  labs(x = "Numărul de copii", y = "Număr cazuri", fill = "Abany") +
  theme_minimal()

#plot ABANY si EDUC
ggplot(bd, aes(x = educ, fill = abany)) +
  geom_bar(position = "stack") +            
  labs(y = "Număr cazuri")

ggplot(bd, aes(x = educ, fill = factor(abany))) +
  geom_histogram(binwidth = 5, position = "stack", color = "black") +
  labs(x = "Ani educație", y = "Număr cazuri", fill = "Abany") +
  theme_minimal()


#statistici descriptive
str(bd)
describe(bd)
describeBy(bd$abany, group=bd$abany, digits=4)
summary(bd)
stat.desc(bd$age)
stat.desc(bd$childs)
stat.desc(bd$educ)
stat.desc(bd)

#plots pt statistici descriptive var categoriale
plot(bd$abany) 
plot(bd$abrape) 
plot(bd$abhlth) 
plot(bd$abpoor) 
plot(bd$absingle)
plot(bd$abdefect)
plot(bd$abnomore)
plot(bd$sex)
plot(bd$income)
plot(bd$marital)
plot(bd$reliten)
plot(bd$attend)
plot(bd$polviews) 

#selectare variabile categoriale
cat_vars <- bd %>%
  select(abany,abrape,abhlth,abpoor,absingle,abdefect,abnomore,sex,income,marital,reliten,attend,polviews)

#tabel descriptiv variabile categoriale

#tabel de frecventa 
freq_tables <- lapply(cat_vars, summarytools::freq, plain.ascii = FALSE, style = "rmarkdown")
freq_tables$abany  
freq_tables$abrape
freq_tables$abhlth
freq_tables$abpoor
freq_tables$absingle
freq_tables$abdefect
freq_tables$abnomore
freq_tables$sex
freq_tables$income
freq_tables$marital
freq_tables$reliten
freq_tables$attend
freq_tables$polviews


#plots pt statistici descriptive var numerice
hist(bd$age)
hist(bd$childs)
hist(bd$educ)


#transformare variabile categoriale cu multe categorii in variabile cu 3 categorii
#INCOME: 1-12 in 3 trepte
num_code <- function(x) {
  if (is.numeric(x)) return(x)
  if (is.factor(x)) {
    lev <- levels(x)
    nums <- suppressWarnings(readr::parse_number(lev))
    if (all(!is.na(nums))) {
      x <- factor(x, levels = lev[order(nums)], ordered = TRUE)
      return(as.integer(x))
    } else {
      x <- factor(x, levels = lev, ordered = TRUE)
      return(as.integer(x))
    }
  }
  suppressWarnings(readr::parse_number(as.character(x)))
}
inc_code <- num_code(bd$income)
bd$income3 <- cut(inc_code,
                  breaks = c(-Inf, 4, 8, Inf),
                  labels = c("mic","mediu","mare"),
                  right = TRUE, include.lowest = TRUE)

# ATTEND: 0–8 in trei trepte
bd$attend3 <- dplyr::case_when(
  bd$attend %in% c(0,1,2) ~ "rare",
  bd$attend %in% c(3,4,5) ~ "ocazional",
  bd$attend %in% c(6,7,8) ~ "frecvent",
  TRUE ~ NA_character_
) |> factor(levels = c("rare","ocazional","frecvent"), ordered = TRUE)

# POLVIEWS: 1–7 in trei trepte
bd$polviews3 <- dplyr::case_when(
  bd$polviews %in% c(1,2,3) ~ "liberal",
  bd$polviews == 4          ~ "centru",
  bd$polviews %in% c(5,6,7) ~ "conservator",
  TRUE ~ NA_character_
) |> factor(levels = c("liberal","centru","conservator"), ordered = TRUE)

table(bd$income3, useNA="ifany")
table(bd$attend3, useNA="ifany")
table(bd$polviews3, useNA="ifany")

bd$attend3<- as.numeric(bd$attend3)    
bd$polviews3<- as.numeric(bd$polviews3)
bd$income3<- as.numeric(bd$income3) 

table(bd$income3, useNA="ifany")
table(bd$attend3, useNA="ifany")
table(bd$polviews3, useNA="ifany")

bd$attend3<- as.factor(bd$attend3)    
bd$polviews3<- as.factor(bd$polviews3)
bd$income3<- as.factor(bd$income3) 


#regresii logistice binomiale simple
#numerice
glm(abany ~ age, data = bd, family = binomial())
glm(abany ~ educ, data = bd, family = binomial())
glm(abany ~ childs, data = bd, family = binomial())

#categoriale
glm(abany ~ abrape, data = bd, family = binomial())
glm(abany ~ abhlth, data = bd, family = binomial())
glm(abany ~ abpoor, data = bd, family = binomial())
glm(abany ~ absingle, data = bd, family = binomial())
glm(abany ~ abdefect, data = bd, family = binomial())
glm(abany ~ abnomore, data = bd, family = binomial())
glm(abany ~ sex, data = bd, family = binomial())
glm(abany ~ income3, data = bd, family = binomial())
glm(abany ~ marital, data = bd, family = binomial())
glm(abany ~ reliten, data = bd, family = binomial())
glm(abany ~ attend3, data = bd, family = binomial())
glm(abany ~ polviews3, data = bd, family = binomial())



#analize preliminare
#verificarea frecventelor asteptate - testul GOF
bd_gof <- bd[bd$abany %in% c("1","2"), ]
bd_gof$abany <- droplevels(bd_gof$abany)
vars_gof <- c("abrape","abhlth","abpoor","absingle","abdefect","abnomore",
              "sex","income3","marital","reliten","attend3","polviews3",
              "ageb","educ","childs")

# funcție base R: build tabel, rulează chisq.test, verifică expected
gof_expected_check <- function(data, y, x, min_exp = 1, max_prop_lt5 = 0.20) {
  # scoatem NA-urile doar pentru perechea curentă
  dd <- data[complete.cases(data[, c(y, x)]), c(y, x)]
  dd[[y]] <- droplevels(as.factor(dd[[y]]))
  dd[[x]] <- droplevels(as.factor(dd[[x]]))
  
  tab <- table(dd[[y]], dd[[x]])
  
  # dacă nu are sens (o singură categorie pe una din axe) -> nu putem evalua
  if (nrow(tab) < 2 || ncol(tab) < 2) {
    return(data.frame(
      predictor = x,
      n_obs = nrow(dd),
      dim_table = paste0(nrow(tab), "x", ncol(tab)),
      min_expected = NA_real_,
      prop_expected_lt5 = NA_real_,
      cond_min_gt1 = NA,
      cond_lt5_le20pct = NA,
      recommend = "NU se poate testa: prea puține categorii (2x2 minim necesar)",
      stringsAsFactors = FALSE
    ))
  }
  
  # chisq.test fără Yates ca să păstrezi expected-ul standard
  ct <- suppressWarnings(chisq.test(tab, correct = FALSE))
  
  expv <- ct$expected
  minE <- min(expv)
  propLt5 <- mean(expv < 5)
  
  cond1 <- (minE > min_exp)         # expected > 1
  cond2 <- (propLt5 <= max_prop_lt5) # max 20% < 5
  
  rec <- if (cond1 && cond2) {
    "OK: condițiile expected sunt îndeplinite"
  } else if (!cond1 && !cond2) {
    "PROBLEMĂ: min expected <= 1 și >20% expected <5 -> regrupează sau renunță la variabilă / alt test"
  } else if (!cond1) {
    "PROBLEMĂ: min expected <= 1 -> regrupează categorii sau renunță la variabilă / alt test"
  } else {
    "PROBLEMĂ: >20% expected <5 -> regrupează categorii sau renunță la variabilă / alt test"
  }
  
  data.frame(
    predictor = x,
    n_obs = nrow(dd),
    dim_table = paste0(nrow(tab), "x", ncol(tab)),
    min_expected = round(minE, 3),
    prop_expected_lt5 = round(propLt5, 3),
    cond_min_gt1 = cond1,
    cond_lt5_le20pct = cond2,
    recommend = rec,
    stringsAsFactors = FALSE
  )
}

# rulează pentru toate variabilele cerute
gof_results <- do.call(rbind, lapply(vars_gof, function(v) {
  gof_expected_check(bd_gof, y = "abany", x = v)
}))

# ordonează ca să vezi primele cele cu probleme (min_expected mic, multe <5)
gof_results <- gof_results[order(gof_results$cond_min_gt1, gof_results$cond_lt5_le20pct,
                                 gof_results$min_expected, -gof_results$prop_expected_lt5), ]

print(gof_results)

# opțional: vezi exact expected-urile pentru o variabilă problematică
# (schimbă numele predictorului după ce te uiți în gof_results)
show_expected_table <- function(data, y, x) {
  dd <- data[complete.cases(data[, c(y, x)]), c(y, x)]
  dd[[y]] <- droplevels(as.factor(dd[[y]]))
  dd[[x]] <- droplevels(as.factor(dd[[x]]))
  tab <- table(dd[[y]], dd[[x]])
  ct <- suppressWarnings(chisq.test(tab, correct = FALSE))
  list(observed = tab, expected = round(ct$expected, 2))
}

# exemplu:
show_expected_table(bd_gof, "abany", "reliten")


#verificarea frecventelor 0
bd0 <- bd
bd0$abany <- droplevels(bd0$abany)

vars_zero <- c("abrape","abhlth","abpoor","absingle","abdefect","abnomore",
               "sex","income3","marital","reliten","attend3","polviews3",
               "ageb","educ","childs")

zero_check <- function(data, y, x) {
  dd <- data[complete.cases(data[, c(y, x)]), c(y, x)]
  dd[[y]] <- droplevels(as.factor(dd[[y]]))
  dd[[x]] <- droplevels(as.factor(dd[[x]]))
  
  tab <- table(dd[[y]], dd[[x]])
  zero_cells <- sum(tab == 0)
  total_cells <- length(tab)
  prop_zero <- zero_cells / total_cells
  
  data.frame(
    predictor = x,
    n_obs = nrow(dd),
    dim_table = paste0(nrow(tab), "x", ncol(tab)),
    zero_cells = zero_cells,
    prop_zero = round(prop_zero, 3),
    has_zero = (zero_cells > 0),
    stringsAsFactors = FALSE
  )
}

zero_results <- do.call(rbind, lapply(vars_zero, function(v) zero_check(bd0, "abany", v)))

# ordonam ca sa vezi primele variabile cu probleme
zero_results <- zero_results[order(-zero_results$zero_cells, -zero_results$prop_zero), ]
print(zero_results)

# functie utila: arata EXACT unde sunt celulele 0 (ce combinatie y-x)
show_zero_cells <- function(data, y, x) {
  dd <- data[complete.cases(data[, c(y, x)]), c(y, x)]
  dd[[y]] <- droplevels(as.factor(dd[[y]]))
  dd[[x]] <- droplevels(as.factor(dd[[x]]))
  tab <- table(dd[[y]], dd[[x]])
  
  if (sum(tab == 0) == 0) {
    cat("Nu exista celule 0 pentru", x, "\n")
    return(invisible(NULL))
  }
  
  idx <- which(tab == 0, arr.ind = TRUE)
  out <- data.frame(
    abany_level = rownames(tab)[idx[,1]],
    x_level = colnames(tab)[idx[,2]],
    stringsAsFactors = FALSE
  )
  print(out)
  cat("\nTabel observat:\n")
  print(tab)
}

# Exemplu: daca apare 0 la educ
show_zero_cells(bd0, "abany", "educ")


#verificarea liniaritatii logitului - testul box-tidwell
# abany ca factor cu 2 niveluri (1/2) -> glm binomial ok
bd_lin <- bd
bd_lin$abany <- droplevels(as.factor(bd_lin$abany))

# Pentru ln(x), avem nevoie ca x > 0.
# age si educ sunt >0; childs poate avea 0, deci folosim childs+1.
bd_lin$childs1 <- bd_lin$childs + 1

# Termeni Box–Tidwell: x * ln(x)
bd_lin$age_bt   <- bd_lin$age   * log(bd_lin$age)
bd_lin$educ_bt  <- bd_lin$educ  * log(bd_lin$educ)
bd_lin$childs_bt <- bd_lin$childs1 * log(bd_lin$childs1)

# Model Box–Tidwell cu toti cei 3 predictori simultan
m_bt <- glm(abany ~ age + age_bt + educ + educ_bt + childs1 + childs_bt,
            data = bd_lin, family = binomial())

summary(m_bt)

# Extrage p-value-urile DOAR pentru termenii bt (cei care testeaza nelinearitatea)
p_bt <- coef(summary(m_bt))[c("age_bt","educ_bt","childs_bt"), "Pr(>|z|)"]
p_bt

# Verdict simplu
if (all(p_bt > 0.05)) {
  cat("\nOK: nu exista dovezi de nelinearitate (toti termenii x*ln(x) sunt nesemnificativi).\n")
} else {
  cat("\nATENTIE: cel putin un termen x*ln(x) e semnificativ -> posibila nelinearitate.\n")
}

#--------------------------------------------------------
# Verificare grafica: scatter intre predictor si log-odds (logit)
# Pentru fiecare valoare a predictorului calculam:
# logit(p) = ln(p / (1-p)), unde p = proportia(abany==1)
#--------------------------------------------------------

# Functie helper pentru logit, cu protectie pt 0/1
logit <- function(p) log(p / (1 - p))

plot_logit_scatter <- function(data, xvar, yvar = "abany", target_level = "1") {
  # proportia de "1" pe fiecare valoare a lui x
  tmp <- aggregate((data[[yvar]] == target_level) ~ data[[xvar]],
                   FUN = mean)
  names(tmp) <- c("x", "p")
  
  # protectie pt p=0 sau p=1 (altfel logit devine Inf)
  eps <- 1e-6
  tmp$p[tmp$p <= 0] <- eps
  tmp$p[tmp$p >= 1] <- 1 - eps
  
  tmp$logit <- logit(tmp$p)
  
  plot(tmp$x, tmp$logit,
       xlab = xvar, ylab = "logit(P(ABANY=1))",
       main = paste("Scatter:", xvar, "vs logit(P(ABANY=1))"))
  abline(lm(logit ~ x, data = tmp), lty = 2)
}

plot_logit_scatter(bd_lin, "age")
plot_logit_scatter(bd_lin, "educ")
plot_logit_scatter(bd_lin, "childs")


#verificarea coliniaritatii intre variabilele explicative
num_vars <- bd[, c("age", "educ", "childs")]
num_vars <- data.frame(lapply(num_vars, as.numeric))

# 1) Tabelul de corelatii (Pearson + optional Spearman)
cor_pearson <- cor(num_vars, use = "complete.obs", method = "pearson")
cor_spearman <- cor(num_vars, use = "complete.obs", method = "spearman")

cor_pearson
cor_spearman

# 2) Teste specifice: cor.test pentru fiecare pereche (Pearson)
cor.test(num_vars$age,   num_vars$educ,   method = "pearson")
cor.test(num_vars$age,   num_vars$childs, method = "pearson")
cor.test(num_vars$educ,  num_vars$childs, method = "pearson")

# 3) Verificare grafica rapida (scatterplot matrix)
pairs(num_vars, main = "Scatterplot matrix: age, educ, childs")

# 4) VIF
vif_base <- function(dat) {
  dat <- data.frame(dat)
  out <- numeric(ncol(dat))
  names(out) <- colnames(dat)
  
  for (j in seq_len(ncol(dat))) {
    y <- dat[[j]]
    X <- dat[, -j, drop = FALSE]
    m <- lm(y ~ ., data = X)
    r2 <- summary(m)$r.squared
    out[j] <- 1 / (1 - r2)
  }
  out
}

vif_vals <- vif_base(num_vars)
vif_vals


#========================================================
# CONTINUARE (rulează după codul tău existent) – CERINȚE a/b/c
# (a) Ecuația modelului final (coeficienți / OR)
# (b) Etapele intermediare de selectare variabile (screening + eliminări + confounder + retest)
# (c) Output pentru interpretare (OR, CI, p; fit)
#========================================================

#-----------------------------
# 0) Pachete necesare
#-----------------------------
suppressPackageStartupMessages({
  library(dplyr)
  library(broom)
  library(pscl)
  library(ResourceSelection)
  library(pROC)
  library(writexl)
})

#-----------------------------
# 1) Definire Y binar + filtrare răspunsuri valide (YES/NO)
#-----------------------------
bdm <- bd %>%
  filter(abany %in% c("1","2")) %>%
  mutate(abany_bin = ifelse(abany == "1", 1, 0))

# păstrăm doar răspunsuri valide la predictori (evităm D/N/I/S/R etc.)
bin_pred <- c("abrape","abhlth","abpoor","absingle","abdefect","abnomore","sex")
for(v in bin_pred){
  bdm <- bdm %>% filter(.data[[v]] %in% c("1","2"))
}

bdm <- bdm %>%
  filter(reliten %in% c("1","2","3","4")) %>%
  filter(marital %in% c("1","2","3","4","5")) %>%
  filter(attend3 %in% c("1","2","3"),
         polviews3 %in% c("1","2","3"),
         income3 %in% c("1","2","3")) %>%
  filter(!is.na(age), !is.na(educ), !is.na(childs))

#-----------------------------
# 2) Referințe (baseline) pentru factori
#-----------------------------
relevel_to <- function(x, ref) relevel(as.factor(x), ref = ref)

bdm$abrape   <- relevel_to(bdm$abrape,   "2")
bdm$abhlth   <- relevel_to(bdm$abhlth,   "2")
bdm$abpoor   <- relevel_to(bdm$abpoor,   "2")
bdm$absingle <- relevel_to(bdm$absingle, "2")
bdm$abdefect <- relevel_to(bdm$abdefect, "2")
bdm$abnomore <- relevel_to(bdm$abnomore, "2")
bdm$sex      <- relevel_to(bdm$sex,      "1")

bdm$income3   <- relevel_to(bdm$income3,   "1")
bdm$attend3   <- relevel_to(bdm$attend3,   "1")
bdm$polviews3 <- relevel_to(bdm$polviews3, "1")

bdm$reliten <- relevel_to(bdm$reliten, "1")
bdm$marital <- relevel_to(bdm$marital, "1")

#-----------------------------
# 3) Funcții utile: LR global, drop1 LR, OR+CI, confounder delta-beta
#-----------------------------
lr_p_global <- function(model){
  dd <- drop1(model, test="Chisq")
  dd <- dd[rownames(dd) != "<none>", , drop=FALSE]
  pcol <- grep("^Pr\\(>.*\\)$", colnames(dd), value = TRUE)
  if(length(pcol) == 0) stop("Nu am găsit coloana p-value în drop1().")
  setNames(dd[[pcol[1]]], rownames(dd))
}

drop1_lr_table <- function(model){
  dd <- drop1(model, test="Chisq")
  dd <- dd[rownames(dd) != "<none>", , drop=FALSE]
  dd <- data.frame(term = rownames(dd), dd, check.names = FALSE, row.names = NULL)
  pcol <- grep("^Pr\\(>.*\\)$", names(dd), value = TRUE)
  if(length(pcol) == 0) stop("Nu am găsit coloana p-value în drop1().")
  dd %>% arrange(desc(.data[[pcol[1]]]))
}

tidy_or <- function(model){
  s <- summary(model)$coefficients
  out <- data.frame(
    term = rownames(s),
    beta = s[,1],
    se   = s[,2],
    z    = s[,3],
    p    = s[,4],
    row.names = NULL
  )
  out$OR <- exp(out$beta)
  out$CI_low  <- exp(out$beta - 1.96*out$se)
  out$CI_high <- exp(out$beta + 1.96*out$se)
  out
}

delta_beta <- function(mod_big, mod_small){
  b1 <- coef(mod_big)
  b0 <- coef(mod_small)
  common <- intersect(names(b1), names(b0))
  b1 <- b1[common]; b0 <- b0[common]
  db <- (b0 - b1) / b1 * 100
  out <- data.frame(term = common,
                    beta_full = b1,
                    beta_reduced = b0,
                    delta_beta_pct = db,
                    row.names = NULL)
  out[order(-abs(out$delta_beta_pct)), ]
}

#-----------------------------
# 4) (b) Screening univariat (p<0.20) pe lista de candidați
#-----------------------------
cand <- c("abrape","abhlth","abpoor","absingle","abdefect","abnomore",
          "age","educ","childs",
          "sex","income3","marital","reliten","attend3","polviews3")

uni_tbl <- lapply(cand, function(v){
  f <- as.formula(paste("abany_bin ~", v))
  m <- glm(f, data = bdm, family = binomial())
  p_global <- drop1(m, test = "Chisq")[2, "Pr(>Chi)"]
  data.frame(predictor = v, p_global_LR = as.numeric(p_global), AIC = AIC(m))
}) %>% bind_rows() %>% arrange(p_global_LR)

vars_step1 <- uni_tbl %>% filter(p_global_LR < 0.20) %>% pull(predictor)

#-----------------------------
# 5) Model multiplu inițial (m_full) cu variabilele din screening
#-----------------------------
form_init <- as.formula(paste("abany_bin ~", paste(vars_step1, collapse = " + ")))
m_full <- glm(form_init, data = bdm, family = binomial())

#-----------------------------
# 6) (b) Eliminare treptată cu LR global (drop1), cu verificare confounder
#    - scoate variabile cu p>0.05 una câte una (cea mai mare p)
#    - păstrează dacă este confounder (|Δβ%|>20% pe coeficienți cheie)
#-----------------------------
purposeful_select <- function(model,
                              alpha_remove = 0.05,
                              confound_cut = 20,
                              protect_terms = character()){
  steps <- list()
  current <- model
  i <- 0
  
  repeat{
    i <- i + 1
    dtab <- drop1_lr_table(current)
    # coloana p
    pcol <- grep("^Pr\\(>.*\\)$", names(dtab), value = TRUE)[1]
    
    # candidați de eliminat: p>alpha, în afară de protect_terms
    dtab2 <- dtab %>%
      filter(!term %in% protect_terms) %>%
      arrange(desc(.data[[pcol]]))
    
    if(nrow(dtab2) == 0) break
    
    worst <- dtab2$term[1]
    worst_p <- dtab2[[pcol]][1]
    
    if(is.na(worst_p) || worst_p <= alpha_remove) break
    
    # model redus
    reduced <- update(current, as.formula(paste(". ~ . -", worst)))
    
    # LR test între modele
    lr <- anova(reduced, current, test="Chisq")
    
    # confounder check (Δβ% pe coeficienții comuni)
    db <- delta_beta(current, reduced)
    is_confound <- any(abs(db$delta_beta_pct) > confound_cut, na.rm = TRUE)
    
    # dacă e confounder -> nu eliminăm; îl protejăm și continuăm
    if(is_confound){
      protect_terms <- unique(c(protect_terms, worst))
      steps[[i]] <- list(
        step = i,
        action = "KEEP_confouder",
        term = worst,
        p_global = worst_p,
        lr_test = lr,
        delta_beta = db,
        model = current
      )
      if(length(protect_terms) == length(unique(c(protect_terms, all.vars(formula(current))))) ) break
      next
    } else {
      # eliminăm dacă LR nu arată deteriorare semnificativă (p>0.05)
      # (dacă p<0.05, păstrăm; aici rămâne în model)
      lr_p <- lr$`Pr(>Chi)`[2]
      if(!is.na(lr_p) && lr_p < alpha_remove){
        protect_terms <- unique(c(protect_terms, worst))
        steps[[i]] <- list(
          step = i,
          action = "KEEP_LR_sig",
          term = worst,
          p_global = worst_p,
          lr_test = lr,
          delta_beta = db,
          model = current
        )
        next
      } else {
        steps[[i]] <- list(
          step = i,
          action = "DROP",
          term = worst,
          p_global = worst_p,
          lr_test = lr,
          delta_beta = db,
          model = reduced
        )
        current <- reduced
      }
    }
  }
  
  list(final_model = current, steps = steps, protected = protect_terms)
}

sel <- purposeful_select(m_full, alpha_remove = 0.05, confound_cut = 20,
                         protect_terms = c("absingle","abnomore"))

m_final_core <- sel$final_model
steps_list <- sel$steps

# tabel cu pași (cerința b)
steps_tbl <- lapply(steps_list, function(x){
  lr_p <- x$lr_test$`Pr(>Chi)`[2]
  data.frame(
    step = x$step,
    term = x$term,
    action = x$action,
    p_global_drop1 = x$p_global,
    LR_p_modelcomp = as.numeric(lr_p)
  )
}) %>% bind_rows()

#-----------------------------
# 7) (b) Re-testare variabile excluse din screening (age, income3) una câte una
#-----------------------------
excluded <- setdiff(cand, vars_step1)

retest_tbl <- lapply(excluded, function(v){
  m_try <- update(m_final_core, as.formula(paste(". ~ . +", v)))
  lr <- anova(m_final_core, m_try, test="Chisq")
  data.frame(
    added = v,
    LR_p = as.numeric(lr$`Pr(>Chi)`[2]),
    AIC_base = AIC(m_final_core),
    AIC_added = AIC(m_try)
  )
}) %>% bind_rows() %>% arrange(LR_p)

# adăugăm automat orice variabilă exclusă care îmbunătățește (p<0.05)
m_final <- m_final_core
added_vars <- character()

for(v in excluded){
  m_try <- update(m_final, as.formula(paste(". ~ . +", v)))
  lr <- anova(m_final, m_try, test="Chisq")
  lr_p <- as.numeric(lr$`Pr(>Chi)`[2])
  if(!is.na(lr_p) && lr_p < 0.05){
    m_final <- m_try
    added_vars <- c(added_vars, v)
  }
}

#-----------------------------
# 8) (a) Ecuația modelului final (coeficienți) + (c) tabel OR/CI/p
#-----------------------------
coef_final <- coef(m_final)
or_final <- tidy_or(m_final)

#-----------------------------
# 9) (c) Metrici de potrivire (opțional în raport, dar utile)
#-----------------------------
# LR vs nul
m_null <- glm(abany_bin ~ 1, data = bdm, family = binomial())
lr_final_vs_null <- anova(m_null, m_final, test="Chisq")

# Pseudo R2
pseudoR2 <- pscl::pR2(m_final)

# Hosmer-Lemeshow (g=10)
hl <- ResourceSelection::hoslem.test(bdm$abany_bin, fitted(m_final), g=10)

# AUC
pred_p <- predict(m_final, type="response")
roc_obj <- pROC::roc(bdm$abany_bin, pred_p)
auc_val <- as.numeric(pROC::auc(roc_obj))

#-----------------------------
# 10) Export rezultate (tabele pentru lucrare)
#-----------------------------
# ajustez calea dacă vrei alt folder
out_path <- "C:/Users/Denisa/Desktop/an 2/regresie logistica/gss/rezultate_model_final.xlsx"

write_xlsx(
  list(
    univariate_screening = uni_tbl,
    stepwise_history = steps_tbl,
    retest_excluded = retest_tbl,
    final_coefficients = data.frame(term = names(coef_final), beta = as.numeric(coef_final)),
    final_OR_CI = or_final,
    fit_LR_null = as.data.frame(lr_final_vs_null),
    pseudoR2 = as.data.frame(pseudoR2),
    hosmer_lemeshow = data.frame(statistic = hl$statistic, df = hl$parameter, p_value = hl$p.value),
    auc = data.frame(AUC = auc_val)
  ),
  out_path
)

#-----------------------------
# 11) Obiecte principale (pt utilizare ulterioară)
#-----------------------------
m_final
summary(m_final)
drop1(m_final, test="Chisq")
steps_tbl
retest_tbl
or_final
auc_val
hl
pseudoR2

