# Import data from Excel
library(readxl)
path <- file.choose() 
data <- read_excel(path, sheet = 1)

install.packages("readxl")
install.packages("zoo")
install.packages("ggplot2")
install.packages("reshape2")
install.packages("moments")
install.packages("psych")
install.packages("urca")
install.packages("vars")
install.packages("ConnectednessApproach")
install.packages("dplyr")
install.packages("tidyr")
install.packages("ggcorrplot")
install.packages("boot")

library(readxl)
library(zoo)
library(ggplot2)
library(reshape2)
library(moments)
library(psych) # Βιβλιοθήκη για εκτεταμένη περιγραφική στατιστική.
library("urca")
library(vars)
library(ConnectednessApproach)
library(dplyr)
library(tidyr)
library(ggcorrplot)
library(boot)
library("np")

data

# Convert to time series
# library(zoo)
x.date<-seq(as.Date("2010/08/02","%Y/%m/%d"),as.Date("2025/06/30"),"1 weeks")
x.date
data2<-zoo(data[5:10],x.date)  # transform the data to time series object
data2
plot(data2)


################################################################################
################################################################################

### Time series plot ###

# Όλες οι σειρές στο ίδιο γράφημα
# Χρονικές σειρές: 6 στήλες τιμών
cols <- c("blue", "red", "green", "orange", "purple", "brown")

plot(data2,
     screen = 1,         # όλες στο ίδιο γράφημα
     col = cols,
     lwd = 2,
     xlab = "Date",
     ylab = "Price",
     main = "Χρονική Εξέλιξη Τιμών (όλες οι σειρές)")

legend("topleft", legend = colnames(data2),
       col = cols, lty = 1, lwd = 2, cex = 0.8)



# Κάθε σειρά σε ξεχωριστό panel (σε ένα παράθυρο)
plot(data2,
     screen = 1:ncol(data),     # κάθε στήλη σε διαφορετικό panel
     col = c("blue", "red", "green", "orange", "purple", "brown"),
     lwd = 2,
     xlab = "Date",
     ylab = "Price",
     main = "Χρονικές Σειρές (ξεχωριστά panels)")



# Γραφήματα με ggplot2
# library(ggplot2)
# library(reshape2)

# Μετατροπή zoo -> data.frame
df <- fortify.zoo(data2)
df_melt <- melt(df, id.vars = "Index")

# Όλες οι σειρές στο ίδιο plot
ggplot(df_melt, aes(x = Index, y = value, color = variable)) +
  geom_line(size = 1) +
  labs(title = "Virgin and Extra Virgin olive oil prices (weekly data)",
       x = "Date", y = "Price (EUR per 100kg)") +
  theme_minimal()

# Σε ξεχωριστά panels:
ggplot(df_melt, aes(x = Index, y = value, color = variable)) +
  geom_line(size = 1) +
  facet_wrap(~ variable, ncol = 2, scales = "free_y") +
  labs(title = "Virgin and Extra Virgin olive oil prices (weekly data)",
       x = "Date", y = "Price (EUR per 100kg)") +
  theme_minimal() +
  theme(legend.position = "none")


################################################################################
################################################################################


# Omit rows with NA in any column of data
data2 <- na.omit(data2)
data2
dim (data2)

# Take logarithms
ldata<-log(data2)
ldata
plot(ldata)

# Take the differences of the logarithms
ddata<-diff(ldata)
ddata
plot(ddata)


# Descriptive Statistics
summary(data2)
summary(ldata)
summary(ddata)

# Εκτεταμένη περιγραφική στατιστική.
# library(psych)
describe(data2)
describe(ldata)
describe(ddata)



# Stationary test using ADF test
# library("urca")

###################
# Virgin olive oil#
###################

### Stationary test for levels without intercept (drift) and trend (: type=c("none"))

# V_ES
adf_V_ES<-ur.df(ldata[,1],type=c("none"),lags=15,selectlags = "BIC")
summary(adf_V_ES)
plot(adf_V_ES)

# V_IT
adf_V_IT<-ur.df(ldata[,2],type=c("none"),lags=15,selectlags = "BIC")
summary(adf_V_IT)
plot(adf_V_IT)

# V_EL
adf_V_EL<-ur.df(ldata[,3],type=c("none"),lags=15,selectlags = "BIC")
summary(adf_V_EL)
plot(adf_V_EL)



### Stationary test for differences without intercept (drift) and trend (: type=c("none"))

# V_ES
adf_dV_ES<-ur.df(ddata[,1],type=c("none"),lags=15,selectlags = "BIC")
summary(adf_dV_ES)

# V_IT
adf_dV_IT<-ur.df(ddata[,2],type=c("none"),lags=15,selectlags = "BIC")
summary(adf_dV_IT)

# V_EL
adf_dV_EL<-ur.df(ddata[,3],type=c("none"),lags=15,selectlags = "BIC")
summary(adf_dV_EL)



### Stationary test for levels with only intercept (drift) (: type=c("drift"))

# V_ES
adf_V_ES_dr<-ur.df(ldata[,1],type=c("drift"),lags=15,selectlags = "BIC")
summary(adf_V_ES_dr)

# V_IT
adf_V_IT_dr<-ur.df(ldata[,2],type=c("drift"),lags=15,selectlags = "BIC")
summary(adf_V_IT_dr)

# V_EL
adf_V_EL_dr<-ur.df(ldata[,3],type=c("drift"),lags=15,selectlags = "BIC")
summary(adf_V_EL_dr)



### Stationary test for differences with only intercept (drift) (: type=c("drift"))

# V_ES
adf_dV_ES_dr<-ur.df(ddata[,1],type=c("drift"),lags=15,selectlags = "BIC")
summary(adf_dV_ES_dr)

# V_IT
adf_dV_IT_dr<-ur.df(ddata[,2],type=c("drift"),lags=15,selectlags = "BIC")
summary(adf_dV_IT_dr)

# V_EL
adf_dV_EL_dr<-ur.df(ddata[,3],type=c("drift"),lags=15,selectlags = "BIC")
summary(adf_dV_EL_dr)



### Stationary test for levels with intercept (drift) and a trend (: type=c("trend"))

# V_ES
adf_V_ES_drtr<-ur.df(ldata[,1],type=c("trend"),lags=15,selectlags = "BIC")
summary(adf_V_ES_drtr)

# V_IT
adf_V_IT_drtr<-ur.df(ldata[,2],type=c("trend"),lags=15,selectlags = "BIC")
summary(adf_V_IT_drtr)

# V_EL
adf_V_EL_drtr<-ur.df(ldata[,3],type=c("trend"),lags=15,selectlags = "BIC")
summary(adf_V_EL_drtr)



### Stationary test for differences with intercept (drift) and a trend (: type=c("trend"))

# V_ES
adf_dV_ES_drtr<-ur.df(ddata[,1],type=c("trend"),lags=15,selectlags = "BIC")
summary(adf_dV_ES_drtr)

# V_IT
adf_dV_IT_drtr<-ur.df(ddata[,2],type=c("trend"),lags=15,selectlags = "BIC")
summary(adf_dV_IT_drtr)

# V_EL
adf_dV_EL_drtr<-ur.df(ddata[,3],type=c("trend"),lags=15,selectlags = "BIC")
summary(adf_dV_EL_drtr)


#########################
# Extra Virgin olive oil#
#########################

### Stationary test for levels without intercept (drift) and trend (: type=c("none"))

# EV_ES
adf_EV_ES<-ur.df(ldata[,1],type=c("none"),lags=15,selectlags = "BIC")
summary(adf_EV_ES)
plot(adf_EV_ES)

# EV_IT
adf_EV_IT<-ur.df(ldata[,2],type=c("none"),lags=15,selectlags = "BIC")
summary(adf_EV_IT)
plot(adf_EV_IT)

# EV_EL
adf_EV_EL<-ur.df(ldata[,3],type=c("none"),lags=15,selectlags = "BIC")
summary(adf_EV_EL)
plot(adf_EV_EL)



### Stationary test for differences without intercept (drift) and trend (: type=c("none"))

# EV_ES
adf_dEV_ES<-ur.df(ddata[,1],type=c("none"),lags=15,selectlags = "BIC")
summary(adf_dEV_ES)

# EV_IT
adf_dEV_IT<-ur.df(ddata[,2],type=c("none"),lags=15,selectlags = "BIC")
summary(adf_dEV_IT)

# EV_EL
adf_dEV_EL<-ur.df(ddata[,3],type=c("none"),lags=15,selectlags = "BIC")
summary(adf_dEV_EL)



### Stationary test for levels with only intercept (drift) (: type=c("drift"))

# EV_ES
adf_EV_ES_dr<-ur.df(ldata[,1],type=c("drift"),lags=15,selectlags = "BIC")
summary(adf_EV_ES_dr)

# EV_IT
adf_EV_IT_dr<-ur.df(ldata[,2],type=c("drift"),lags=15,selectlags = "BIC")
summary(adf_EV_IT_dr)

# EV_EL
adf_EV_EL_dr<-ur.df(ldata[,3],type=c("drift"),lags=15,selectlags = "BIC")
summary(adf_EV_EL_dr)



### Stationary test for differences with only intercept (drift) (: type=c("drift"))

# EV_ES
adf_dEV_ES_dr<-ur.df(ddata[,1],type=c("drift"),lags=15,selectlags = "BIC")
summary(adf_dEV_ES_dr)

# EV_IT
adf_dEV_IT_dr<-ur.df(ddata[,2],type=c("drift"),lags=15,selectlags = "BIC")
summary(adf_dEV_IT_dr)

# EV_EL
adf_dEV_EL_dr<-ur.df(ddata[,3],type=c("drift"),lags=15,selectlags = "BIC")
summary(adf_dEV_EL_dr)



### Stationary test for levels with intercept (drift) and a trend (: type=c("trend"))

# EV_ES
adf_EV_ES_drtr<-ur.df(ldata[,1],type=c("trend"),lags=15,selectlags = "BIC")
summary(adf_EV_ES_drtr)

# EV_IT
adf_EV_IT_drtr<-ur.df(ldata[,2],type=c("trend"),lags=15,selectlags = "BIC")
summary(adf_EV_IT_drtr)

# EV_EL
adf_EV_EL_drtr<-ur.df(ldata[,3],type=c("trend"),lags=15,selectlags = "BIC")
summary(adf_EV_EL_drtr)



### Stationary test for differences with intercept (drift) and a trend (: type=c("trend"))

# EV_ES
adf_dEV_ES_drtr<-ur.df(ddata[,1],type=c("trend"),lags=15,selectlags = "BIC")
summary(adf_dEV_ES_drtr)

# EV_IT
adf_dEV_IT_drtr<-ur.df(ddata[,2],type=c("trend"),lags=15,selectlags = "BIC")
summary(adf_dEV_IT_drtr)

# EV_EL
adf_dEV_EL_drtr<-ur.df(ddata[,3],type=c("trend"),lags=15,selectlags = "BIC")
summary(adf_dEV_EL_drtr)


################################################################################
################################################################################

# Επιλογή lag
# library(vars)
VARselect(ddata, lag.max = 10, type = "const")$selection
# Διαλέγω 1 lag σύμφωνα με τα κριτήρια HQ και SC.

################################################################################
################################################################################


# TVP-VAR connectedness approach
# Χρησιμοποιώ τις πρώτες διαφορές (ddata)
# library(ConnectednessApproach)
ddata
dim(ddata)


ca_tvp <- ConnectednessApproach(ddata,
                                nlag = 1,              # αριθμός lags στο VAR
                                nfore = 12,            # forecast horizon
                                window.size=NULL,      # μέγεθος κυλιόμενου παραθύρου
                                model = "TVP-VAR",     # time-varying parameter VAR
                                connectedness="Time",  # time-varying connectedness
                                VAR_config=list(TVPVAR=list(kappa1=0.99, 
                                                            kappa2=0.96, 
                                                            prior="BayesPrior")
                                                ))


# Connectedness table (TO, FROM, NET, TCI κλπ)
ca_tvp$TABLE  


################################################################################
################################################################################
# Figures

### Dynamic Total Connectedness Index
PlotTCI(ca_tvp, ylim=c(0,80))

### Net Connectedness Measures
PlotNET(ca_tvp, ylim=c(-60,60))

### Net Pairwise Directional Connectedness Measures
PlotNPDC(ca_tvp, ylim=c(-30,30))

################################################################################
################################################################################


# Tο ποσοστό της συνολικής μεταβλητότητας που προκαλεί μια μεταβλητή στις υπόλοιπες.
colMeans(ca_tvp$TO, na.rm = TRUE)

# Tο ποσοστό της μεταβλητότητας της κάθε μεταβλητής που εξηγείται από shocks στις άλλες.
colMeans(ca_tvp$FROM, na.rm = TRUE)

# NET = TO - FROM -> Ποιος είναι καθαρός μεταδότης και ποιος καθαρός δέκτης.
colMeans(ca_tvp$TO - ca_tvp$FROM, na.rm = TRUE)



##################
# Robustness test#
##################

nfore_vals <- c(6, 9, 12, 18, 24)
nlag_vals  <- c(1, 2)
kappas <- list(c(0.985,0.95), c(0.99,0.96), c(0.995,0.97), c(0.997,0.98))

results <- list()
id <- 1
for (nf in nfore_vals) {
  for (nl in nlag_vals) {
    for (kp in kappas) {
      cat("Running spec:", id, "\n")
      ca <- ConnectednessApproach(ddata,
                                  nlag = nl,
                                  nfore = nf,
                                  model = "TVP-VAR",
                                  VAR_config = list(TVPVAR = list(kappa1 = kp[1],
                                                                  kappa2 = kp[2],
                                                                  prior = "BayesPrior")))
      results[[id]] <- list(spec = paste0("nfore=", nf, "_nlag=", nl, "_k=", kp[1], "_", kp[2]),
                            TCI = ca$TCI,
                            meanTCI = mean(ca$TCI, na.rm=TRUE),
                            NET = colMeans(ca$NET, na.rm=TRUE))
      id <- id + 1
    }
  }
}


# library(dplyr)
# library(tidyr)
# Μετατροπή της λίστας results σε dataframe
results_df <- do.call(rbind, lapply(results, function(x) {
  data.frame(
    spec = x$spec,
    meanTCI = x$meanTCI,
    t(as.data.frame(x$NET))
  )
}))

# Σπάμε τη στήλη spec σε ξεχωριστές στήλες παραμέτρων
results_df <- results_df %>%
  separate(spec, into = c("nfore","nlag","kappa1","kappa2"), sep = "_") %>%
  mutate(
    nfore = as.numeric(sub("nfore=", "", nfore)),
    nlag  = as.numeric(sub("nlag=", "", nlag)),
    kappa1 = as.numeric(sub("k=", "", kappa1)),
    kappa2 = as.numeric(sub("", "", kappa2))
  )

# Αποτελέσματα σε μορφή πίνακα
results_df


### 1. Μέσο TCI (από τον connectedness πίνακα) → πρέπει να μένει στο ίδιο εύρος.
meanTCI_values <- results_df$meanTCI
meanTCI_values
range(meanTCI_values)       # Εύρος, δηλ. τα min και max 
diff(range(meanTCI_values)) # διαφορά max-min
# Result: 2.042405 -> το εύρος είναι μικρό.


### 2. Συσχέτιση των δυναμικών TCI(t) μεταξύ specs → πρέπει να είναι υψηλή (π.χ. >0.8).
TCI_list <- lapply(results, function(x) x$TCI)
TCI_matrix <- do.call(cbind, TCI_list)
colnames(TCI_matrix) <- sapply(results, function(x) x$spec)

# Υπολογισμός της συσχέτισης
TCI_cor <- cor(TCI_matrix, use = "pairwise.complete.obs")
TCI_cor    # Ο πίνακας των συσχετίσεων

mean(TCI_cor)   # 0.9525183

# library(ggcorrplot)
ggcorrplot(TCI_cor,
           hc.order = TRUE,
           type = "lower",
           lab = TRUE,
           lab_size = 2.0,
           colors = c("blue", "white", "red"),
           title = "Correlogram των δυναμικών TCI(t)",
           outline.color = "gray")

# Οι συσχετίσεις > 0.8 -> όλες οι σειρές TCI(t) έχουν παρόμοια δυναμική συμπεριφορά.
# Όλος ο πίνακας συσχετίσεων κόκκινος -> όλα τα specs συσχετίζονται πολύ ισχυρά μεταξύ τους.


### 3. Σταθερότητα πρόσημου του μέτρου NET (πομπός/δέκτης).
# Βλέπω στον πίνακα results_df τις στήλες: V_ES, V_IT, V_EL, EV_ES, EV_IT, EV_EL
# V_ES → σταθερό θετικό πρόσημο → σταθερός πομπός
# V_IT → αλλάζει πρόσημο 
# V_EL → σταθερό αρνητικό πρόσημο → σταθερός δέκτης
# EV_ES → σταθερό θετικό πρόσημο → σταθερός πομπός
# EV_IT → σταθερό θετικό πρόσημο → σταθερός πομπός
# EV_EL → σταθερό αρνητικό πρόσημο → σταθερός δέκτης



###########################
# Υπολογισμός των p-values#
###########################
###δεν χρειάζεται να ξαναφορτώσεις τα δεδομένα, θα τα πάρουμε από πριν..


# Συνάρτηση για bootstrap
###Το data μετά το function είναι γενικό, μετά χρησιμοποιώντας την dca_fun μπορώ να βάλω όποια δεδομένα θέλω, εμείς θα βάλουμε αυτά που έχουμε φορτώσει.
dca_fun <- function(data, i) {
  d1<-data[i,1]
  d2<-data[i,2]
  d3<-data[i,3]
  d4<-data[i,4]
  d5<-data[i,5]
  d6<-data[i,6]
  df=data.frame(d1,d2,d3,d4,d5,d6)
  df=zoo(df)
  index(df)<-index(ddata)
 
  ###Στην ConnectednessApproach χρησιμοποιείς όλες τις παραμέτρους όπως τις χρησιμοποιούσες πριν, πχ time και οχι frequency
  ca <- ConnectednessApproach(df,
                              nlag = 1,              # αριθμός lags στο VAR
                              nfore = 12,            # forecast horizon
                              window.size=NULL,      # μέγεθος κυλιόμενου παραθύρου
                              model = "TVP-VAR",     # time-varying parameter VAR
                              connectedness="Time",  # time-varying connectedness
                              VAR_config=list(TVPVAR=list(kappa1=0.99, 
                                                          kappa2=0.96, 
                                                          prior="BayesPrior")
      )
    )
  
      
  # Πίνακας connectedness
  ###νομίζω στο TABLE είναι τα δεδομένα και όχι στο TABLE_connectedness
  cell <- ca$TABLE["NET","FROM"]
  split_vals <- strsplit(cell, "/")[[1]] 
  val <- as.numeric(split_vals[2])
  ca$TABLE["NET","FROM"]<-val
  as.numeric(ca$TABLE[c(1:7,9),])
  
}


# bootstrap
bst <- b.star(ddata)               # μήτρα [vars x 2]
l_sb <- round(median(bst[, "BstarSB"], na.rm = TRUE))
l_sb <- max(l_sb, 2)               # ασφάλεια για πολύ μικρά
l_sb

###βάζω 30 αλλά πρέπει να το αυξήσουμε
dca_fun(ddata)
set.seed(123)
boot.out = tsboot(ddata, statistic = dca_fun, R=30, l=l_sb, sim="geom")
boot.out
str(boot.out)
boot.out$t0 # THE BOOTSTRAP ESTIMATES

NT=length(boot.out$t0)
P=matrix(NA,NT,2) 
###compute the p-values
for (i in 1:NT) {
  RJ=c(1)
  TRJ=t(RJ)
  vcov_D=cov(boot.out$t)[c(i),c(i)]
  M=boot.out$t0[c(i)]
  MJ=M%*%RJ
  P[i,1]=MJ
  TMJ=t(MJ)
  
  GJ=TRJ%*%vcov_D%*%RJ
  
  FJ=solve(GJ)
  chi_test_D=MJ%*%(FJ)%*%TMJ 
  P[i,2]=1-pchisq(chi_test_D,1)
}
P=round(P,3)
P



###############
#Symmetry test#
###############

dca_sym_fun <- function(data, i) {
  d1<-data[i,1]
  d2<-data[i,2]
  d3<-data[i,3]
  d4<-data[i,4]
  d5<-data[i,5]
  d6<-data[i,6]
  df=data.frame(d1,d2,d3,d4,d5,d6)
  df=zoo(df)
  index(df)<-index(ddata)
  
  # Υπολογισμός connectedness
  ca <- ConnectednessApproach(
    df,
    nlag = 1,
    nfore = 12,
    model = "TVP-VAR",
    connectedness = "Time",
    VAR_config = list(TVPVAR = list(kappa1=0.99, kappa2=0.96, prior="BayesPrior"))
  )
  
  # Δημιουργία πίνακα 6x6
  vars <- colnames(df)
  n <- length(vars)
  sym_table <- matrix(0, n, n, dimnames = list(vars, vars))
  
  for (i_var in vars) {
    for (j_var in vars) {
      sym_table[i_var, j_var] <- as.numeric(ca$TABLE[i_var, j_var]) -
        as.numeric(ca$TABLE[j_var, i_var])
    }
  }
  
  # Επιστρέφουμε τον πίνακα σαν vector (για tsboot)
  return(as.numeric(sym_table))
}


# bootstrap
# Το R θα το αυξήσουμε (R=2500)
dca_sym_fun(ddata)
set.seed(123)
boot.out = tsboot(ddata, statistic = dca_sym_fun, R=30, l=l_sb, sim="geom")
boot.out
str(boot.out)
boot.out$t0 # THE BOOTSTRAP ESTIMATES


sym_matrix <- matrix(boot.out$t0, nrow = 6, ncol = 6,
                     dimnames = list(colnames(ddata)[1:6], colnames(ddata)[1:6]))
sym_matrix


