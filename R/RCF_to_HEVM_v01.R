# "From Reference Classes to Hierarchical Earned-Value Management: A Path-Dependent Framework for Project Forecasting"

# Path-Dependent Similarity Forecasting: Residential Construction Projects

# ==============
# 1. Library
# ==============

library(ggplot2)
library(readxl)
library(coda)
library(dplyr)   
library(latex2exp) # Latex labels
library(psych)
library(quantreg)
library(cmdstanr)   # Stan
library(glue)  
library(reshape2) 

# ==============
# 2. GHENT table
# ==============

df_GHENT <- read.csv("../DF_GHENT_MAIN.csv", header = TRUE)

# === Standardised Reference Class: 

# Linearised points in Earned-Value

df_STD_REF <- read.csv("../DF_TS_MOD4.csv", header = TRUE)

# === Processing

# === Reference Class: 6 Residential Construction Projects

df_REF <- df_GHENT[df_GHENT$ID %in% c("C2011-10","C2012-17","C2013-07","C2014-07","C2015-30","C2015-35"), ]

# === Log Cost return variable

df_STD_REF$z_T <- log(df_STD_REF$COST_NORM/df_STD_REF$TIME_TAU)
  
# === Train dataset Standardized

project_ID <- "C2015-30"

cutoff_tau <- 0.3   # Initial Tracking point

cutoff_TIME_ID <- 3

df_STD_REF_TRAIN <- df_STD_REF[-which(df_STD_REF$ID == project_ID & df_STD_REF$TIME_TAU > cutoff_tau), ]

test_index <- unique(df_STD_REF[which(df_STD_REF$ID == project_ID), ]$PROJ_ID)   # Project index
  
# === Train dataset

df_REF_TRAIN <- df_REF[-which(df_REF$ID == project_ID & df_REF$TIME_TAU > cutoff_tau), ]

# === Test dataset 
df_test_REF <- df_REF[which(df_REF$ID == project_ID), ] # Test dataset full ongoing project

df_test <- df_STD_REF[which(df_STD_REF$ID == project_ID), ] # Test standardised dataset full ongoing project

df_train_P <- df_STD_REF[which(df_STD_REF$ID == project_ID & df_STD_REF$TIME_ID <= cutoff_TIME_ID), ] # Train standardised dataset for ongoing projects: e.g. 3 points

df_train_REF_P <- df_REF[which(df_REF$ID == project_ID & df_REF$TIME_TAU <= cutoff_tau), ] # Train dataset for ongoing projects: 3 points

Ta <- length(unique(df_train_P$TIME_ID)) # Tracking points test project train dataset

# ==============
# 3. RCF
# ==================

# 3.1 Table Quantiles

# Declaring an empty data frame
d_est <- data.frame(TIME_ID = double(),
                    '17%'= double(),
                    '33%'= double(),
                    '50%'= double(),
                    '67%'= double(),
                    '83%'= double(),
                   stringsAsFactors = FALSE,
                   check.names = FALSE)

# Appending Quantiles

for (q in seq(1, Ta, by = 1)) { # Note sequence is inclusive, i.e. 0.4 and 1 in range
  quant <- rep(df_train_P[which(df_train_P$TIME_ID == q), ]$COST_NORM,5)
  new_row <- append(q,as.list(quant))
  d_est[nrow(d_est) + 1,] <- new_row
}

for (q in seq(Ta+1, 10, by = 1)) { # Note sequence is inclusive, i.e. 0.4 and 1 in range
  quant <- sort(df_STD_REF_TRAIN[which(df_STD_REF_TRAIN$TIME_ID == q), ]$COST_NORM)
  new_row <- append(q,as.list(quant))
  d_est[nrow(d_est) + 1,] <- new_row
}

# For Pinball_Loss

d_est_RCF <- d_est

# Plot

p <- ggplot() +
  theme_bw(base_size=18) +
  geom_ribbon(data=d_est, aes(x=TIME_ID, ymin=`17%`, ymax=`83%`), fill='black', alpha=1/6) +
  geom_ribbon(data=d_est, aes(x=TIME_ID, ymin=`33%`, ymax=`67%`), fill='black', alpha=2/6) +
  geom_line(data=d_est, aes(x=TIME_ID, y=`50%`), linewidth=1) +
  geom_point(data=df_test, aes(x=TIME_ID, y=COST_NORM), shape=16, size=2.5) +
  geom_vline(xintercept=Ta, linetype='dashed') +
  coord_cartesian(xlim=c(1, 10)) +
  labs(x=TeX(r"(Earned-Value ($\tau)$)"), y='Normalised Cost (c)')

p + scale_x_continuous(breaks=seq(0,10,by=1),labels=c("0" = "0","1" = "0.1", "2" = "0.2", "3" = "0.3", "4" = "0.4", "5" = "0.5", "6" = "0.6", "7" = "0.7", "8" = "0.8", "9" = "0.9", "10" = "1")) + scale_y_continuous(breaks=seq(0,1.25,by=0.25))

# ==============
# 4. Quantile Regression
# ==============
# Consider the table "df_REF_TRAIN" for quantile regression

df <- df_REF_TRAIN

# 4.1 Scatter plot

p <- ggplot(df[df$BETA < 10,], aes(TIME_TAU, COST_NORM)) +  
      geom_point(aes(color=ID), show.legend = FALSE,shape=16,size=4) +
  scale_colour_viridis_d() +
      geom_point(data = df %>% filter(ID == project_ID), color = "black",shape=10,size=4) +
      theme_bw(base_size=20) +
      labs(x=TeX(r"(Earned-Value ($\tau)$)"), y='Normalised Cost (c)')

p + theme(legend.position="none", axis.title = element_text(size = 18,color = "black",face = "bold")) + scale_x_continuous(breaks=seq(0,1,by=0.1)) + scale_y_continuous(breaks=seq(0,1.25,by=0.25))

# 4.2 Quantile regression

quant_reg_17 <- rq(COST_NORM ~ TIME_TAU - 1, data = df, tau = 0.17)
quant_reg_33 <- rq(COST_NORM ~ TIME_TAU - 1, data = df, tau = 0.33)
quant_reg_50 <- rq(COST_NORM ~ TIME_TAU - 1, data = df, tau = 0.5)
quant_reg_67 <- rq(COST_NORM ~ TIME_TAU - 1, data = df, tau = 0.67)
quant_reg_83 <- rq(COST_NORM ~ TIME_TAU - 1, data = df, tau = 0.83)

# Plot

# Note: abline stands for a + b*x type of line. We inform intercept and slope

p <- ggplot(df[df$BETA < 10,], aes(TIME_TAU, COST_NORM)) +  
  geom_point(aes(color=ID), show.legend = FALSE,shape=16,size=4) +
  geom_point(data = df %>% filter(ID == project_ID), color = "red",shape=10,size=6) +
  scale_colour_viridis_d() +
  geom_abline(intercept = 0, slope = coef(quant_reg_17),colour="black",size=1,linetype = 2) + # size = thickness
  geom_abline(intercept = 0, slope = coef(quant_reg_33),colour="black",size=1,linetype = 2) +
  geom_abline(intercept = 0, slope = coef(quant_reg_50),colour="black",size=1.5) +
  geom_abline(intercept = 0, slope = coef(quant_reg_67),colour="black",size=1,linetype = 2) +
  geom_abline(intercept = 0, slope = coef(quant_reg_83),colour="black",size=1,linetype = 2) +
  theme_bw(base_size=18) +
  labs(x=TeX(r"(Earned-Value ($\tau)$)"), y='Normalised Cost (c)')

p + theme(legend.position="none", axis.title = element_text(size = 15,color = "black",face = "bold")) + scale_x_continuous(breaks=seq(0,1,by=0.1)) + scale_y_continuous(breaks=seq(0,1.25,by=0.25))

# 4.3 Plot Test Project

# Declaring an empty data frame
d_est <- data.frame(TIME_ID = double(),
                    '17%'= double(),
                    '33%'= double(),
                    '50%'= double(),
                    '67%'= double(),
                    '83%'= double(),
                    stringsAsFactors = FALSE,
                    check.names = FALSE)

# Appending Quantiles

for (q in seq(1, Ta, by = 1)) { # Note sequence is inclusive, i.e. 0.4 and 1 in range
  quant <- rep(df_train_P[which(df_train_P$TIME_ID == q), ]$COST_NORM,5)
  new_row <- append(q,as.list(quant))
  d_est[nrow(d_est) + 1,] <- new_row
}

for (q in seq(Ta+1, 10, by = 1)) { # Note sequence is inclusive, i.e. 0.4 and 1 in range
  quant <- (q/10)*c(coef(quant_reg_17)[[1]],coef(quant_reg_33)[[1]],coef(quant_reg_50)[[1]],coef(quant_reg_67)[[1]],coef(quant_reg_83)[[1]])
  new_row <- append(q,as.list(quant))
  d_est[nrow(d_est) + 1,] <- new_row
}

# For Pinball Loss

d_est_quant <- d_est

# Plot

p <- ggplot() +
  theme_bw(base_size=18) +
  geom_ribbon(data=d_est, aes(x=TIME_ID, ymin=`17%`, ymax=`83%`), fill='turquoise4', alpha=2/6) +
  geom_ribbon(data=d_est, aes(x=TIME_ID, ymin=`33%`, ymax=`67%`), fill='turquoise4', alpha=3/6) +
  geom_line(data=d_est, aes(x=TIME_ID, y=`50%`), linewidth=1) +
  geom_point(data=df_test, aes(x=TIME_ID, y=COST_NORM), shape=16, size=2.5) +
  geom_vline(xintercept=Ta, linetype='dashed') +
  coord_cartesian(xlim=c(1, 10)) +
  labs(x=TeX(r"(Earned-Value ($\tau)$)"), y='Normalised Cost (c)')
  #labs(title=paste("Test Project: ",project_ID),x=TeX(r"(Earned-Value ($\tau)$)"), y='Normalised Cost (c)')

p + scale_x_continuous(breaks=seq(0,10,by=1),labels=c("0" = "0","1" = "0.1", "2" = "0.2", "3" = "0.3", "4" = "0.4", "5" = "0.5", "6" = "0.6", "7" = "0.7", "8" = "0.8", "9" = "0.9", "10" = "1")) + scale_y_continuous(breaks=seq(0,1.25,by=0.25))

# ==============
# 5. Multilevel AR2
# ==============

df_4 <- df_STD_REF

df_train <- df_4[-which(df_4$ID == project_ID), ] # Train dataset for projects in Reference Class (except ongoing project)
df_train_P <- df_4[which(df_4$ID == project_ID & df_4$TIME_ID <= cutoff_TIME_ID), ] # Train dataset for ongoing projects: 3 points
df_test <- df_4[which(df_4$ID == project_ID), ] # Test dataset full ongoing project

# IMPORTANT: Reassign PROJECT ID 6 to 5

# Project ID has to be sequence of natural
df_train$PROJ_ID[df_train$PROJ_ID == 6] <- test_index  # Redefine indexes in train set for STAN compilation

I <- nrow(df_train)
N <- length(unique(df_train$PROJ_ID)) # Number of projects in train dataset 
T <- length(unique(df_train$TIME_ID)) # Tracking points train dataset
Ta <- length(unique(df_train_P$TIME_ID)) # Target project train data points
Tp <- T -Ta
tau <- df_test$TIME_TAU

# Notice that tau is full dim-T vector of time points: 0.1,0.2...1

data <- list(I=I, N=N, T=T, Ta=Ta, Tp=Tp,i2n=df_train$PROJ_ID, i2t=df_train$TIME_ID, Y=df_train$z_T, Ya=df_train_P$z_T,tau=tau)

# AR[2]  Hierarchical, inv-Gamma errors and parameters within fixed interval.
model <- cmdstan_model(stan_file='../AR2_HEVM.stan')

# Fit to data
fit <- model$sample(data=data, seed=123, parallel_chains=4, , 
                    iter_sampling = 4000, 
                    iter_warmup = 2000)

# Summary:

fit$summary()

write.csv(test_sum, paste("./home/AR2lp_",project_ID,".csv", sep=""), row.names=FALSE)

# Export Convergence Plots:

pdf(file=paste("./home/AR2lp_",project_ID,".pdf", sep=""))
plot(as_mcmc.list(fit))
dev.off() 

# COST PLOT

cost_all <- fit$draws('cost_all', format='matrix')

phi1_a <- fit$draws('phi1_a', format='matrix')
phi2_a <- fit$draws('phi2_a', format='matrix')
delta_a <- fit$draws('delta_a', format='matrix')
delta <- fit$draws('delta', format='matrix')
s_y <- fit$draws('s_y', format='matrix')
s_mu <- fit$draws('s_mu', format='matrix')
s_mu_alpha <- fit$draws('smu_alpha', format='matrix')
s_mu_beta <- fit$draws('smu_beta', format='matrix')

# Quantiles:

qua <- apply(cost_all, 2, quantile, probs=c(0.17, 0.33, 0.50, 0.67, 0.83))

d_est <- data.frame(X=1:(Ta+Tp), t(qua), check.names=FALSE)

# For Pinball loss
d_est_AR2 <- d_est

# ===
# 95% Prediction Interval

qua <- apply(cost_all, 2, quantile, probs=c(0.025, 0.15, 0.50, 0.85, 0.975))

d_est <- data.frame(X=1:(Ta+Tp), t(qua), check.names=FALSE)

p <- ggplot() +
  theme_bw(base_size=26) +
  geom_ribbon(data=d_est, aes(x=X, ymin=`2.5%`, ymax=`97.5%`), fill='darkblue', alpha=2/6) +
  geom_ribbon(data=d_est, aes(x=X, ymin=`15%`, ymax=`85%`), fill='darkblue', alpha=3/6) +
  geom_line(data=d_est, aes(x=X, y=`50%`), linewidth=1) +
  geom_point(data=df_test, aes(x=TIME_ID, y=COST_NORM), shape=16, size=2.5) + # Plot test points
  geom_vline(xintercept=Ta, linetype='dashed') +
  coord_cartesian(xlim=c(1, 10)) +
  labs(x=TeX(r"(Earned-Value ($\tau)$)"), y='Normalised Cost (c)') + 
  scale_x_continuous(breaks=seq(0,10,by=1),labels=c("0" = "0","1" = "0.1", "2" = "0.2", "3" = "0.3", "4" = "0.4", "5" = "0.5", "6" = "0.6", "7" = "0.7", "8" = "0.8", "9" = "0.9", "10" = "1")) + scale_y_continuous(breaks=seq(0,1.5,by=0.25))

p 

# ==============
# 6. Multilevel AR1
# ==============

df_4 <- df_STD_REF

df_train <- df_4[-which(df_4$ID == project_ID), ] # Train dataset for projects in Reference Class (except ongoing project)
df_train_P <- df_4[which(df_4$ID == project_ID & df_4$TIME_ID <= cutoff_TIME_ID), ] # Train dataset for ongoing projects: 3 points
df_test <- df_4[which(df_4$ID == project_ID), ] # Test dataset full ongoing project

# IMPORTANT: Reassign PROJECT ID 6 to 5

# Project ID has to be sequence of natural
df_train$PROJ_ID[df_train$PROJ_ID == 6] <- test_index  # Redefine indexes in train set for STAN compilation

I <- nrow(df_train)
N <- length(unique(df_train$PROJ_ID)) # Number of projects in train dataset 
T <- length(unique(df_train$TIME_ID)) # Tracking points train dataset
Ta <- length(unique(df_train_P$TIME_ID)) # Tracking points test project train dataset
Tp <- T -Ta

# Notice that tau is full dim-T vector of time points: 0.1,0.2...1

data <- list(I=I, N=N, T=T, Ta=Ta, Tp=Tp,i2n=df_train$PROJ_ID, i2t=df_train$TIME_ID, Y=df_train$z_T, Ya=df_train_P$z_T,tau=df_test$TIME_TAU)

# Compile Model: AR1
model <- cmdstan_model(stan_file='.../AR1_HEVM.stan')

# Fit to data
fit <- model$sample(data=data, seed=123, parallel_chains=4, , 
             iter_sampling = 4000, 
             iter_warmup = 2000)

# Summary:

fit$summary()

write.csv(test_sum, paste("./home/AR1lp_",project_ID,".csv", sep=""), row.names=FALSE)

# Export Convergence Plots:

pdf(file=paste("./home/AR1lp_",project_ID,".pdf", sep=""))
plot(as_mcmc.list(fit))
dev.off()

# COST PLOT

cost_all <- fit$draws('cost_all', format='matrix')

# ===
# 95% Confidence Interval

qua <- apply(cost_all, 2, quantile, probs=c(0.025, 0.15, 0.50, 0.85, 0.975))

d_est <- data.frame(X=1:(Ta+Tp), t(qua), check.names=FALSE)

p <- ggplot() +
  theme_bw(base_size=16) +
  geom_ribbon(data=d_est, aes(x=X, ymin=`2.5%`, ymax=`97.5%`), fill='darkblue', alpha=2/6) +
  geom_ribbon(data=d_est, aes(x=X, ymin=`15%`, ymax=`85%`), fill='darkblue', alpha=3/6) +
  geom_line(data=d_est, aes(x=X, y=`50%`), linewidth=1) +
  geom_point(data=df_test, aes(x=TIME_ID, y=COST_NORM), shape=16, size=2.5) +
  geom_vline(xintercept=Ta, linetype='dashed') +
  coord_cartesian(xlim=c(1, 10)) +
  labs(title=paste("Project: ",project_ID, "AR[1](95% C.I.)"),x=TeX(r"(Earned-Value ($\tau)$)"), y='Normal Cost (c)') + 
  scale_x_continuous(breaks=seq(0,10,by=1),labels=c("0" = "0","1" = "0.1", "2" = "0.2", "3" = "0.3", "4" = "0.4", "5" = "0.5", "6" = "0.6", "7" = "0.7", "8" = "0.8", "9" = "0.9", "10" = "1")) + scale_y_continuous(breaks=seq(0,1.5,by=0.25))

p 

# Quantiles:

qua <- apply(cost_all, 2, quantile, probs=c(0.17, 0.33, 0.50, 0.67, 0.83))

d_est <- data.frame(X=1:(Ta+Tp), t(qua), check.names=FALSE)

# For Pinball loss
d_est_AR1 <- d_est

# ==============
# 7. Standard Multilevel
# ==============

df_4 <- merge(df_REF,unique(df_STD_REF[c('ID','PROJ_ID')]),by="ID")  

df_train <- df_4[-which(df_4$ID == project_ID & df_4$TIME_TAU > cutoff_tau), ] # Train dataset for projects in Reference Class (except ongoing project)

# Define inputs for prediction

Xp <- seq(cutoff_tau+0.1, 1, by = 0.1)
Np <- length(Xp)

I <- nrow(df_train)
N <- length(unique(df_train$PROJ_ID)) # Number of projects in train dataset 

# Notice that tau is full dim-T vector of time points: 0.1,0.2...1

data <- list(I=I, N=N, i2n=df_train$PROJ_ID, Y=df_train$COST_NORM, X=df_train$TIME_TAU)

# Compile Model: Standard Multilevel
model <- cmdstan_model(stan_file='.../STD_MULTILEVEL_HEVM.stan')

# Fit to data
fit <- model$sample(data=data, seed=123, parallel_chains=4)

# Draws

d_ms <- fit$draws(format='df') # Generate draws from parameter posteriors 
N_ms <- nrow(d_ms)    # Size of draws

# Change column name

names(d_ms)[names(d_ms)==glue("b[{test_index}]")] <- glue("b_{test_index}")

yp_base_ms <- matrix(nrow=N_ms, ncol=Np)  # Baseline matrix
yp_ms <- matrix(nrow=N_ms, ncol=Np)  # Posterior matrix

for (n in 1:Np) {
  yp_base_ms[,n] <- d_ms[[glue("b_{test_index}")]] * Xp[n] 
  yp_ms[,n] <- rnorm(n=N_ms, mean=yp_base_ms[,n], sd=d_ms$s_y) # Posterior
}

qua <- apply(yp_ms, 2, quantile, probs=c(0.17, 0.33, 0.50, 0.67, 0.83))

d_est <- data.frame(X = double(),
                    '17%'= double(),
                    '33%'= double(),
                    '50%'= double(),
                    '67%'= double(),
                    '83%'= double(),
                    stringsAsFactors = FALSE,
                    check.names = FALSE)

# Appending Quantiles

for (q in seq(1, Ta, by = 1)) { # Note sequence is inclusive, i.e. 0.4 and 1 in range
  quant <- rep(df_train_P[which(df_train_P$TIME_ID == q), ]$COST_NORM,5)
  new_row <- append(q/10,as.list(quant))
  d_est[nrow(d_est) + 1,] <- new_row
}

d_est_POST_II <- data.frame(X=Xp, t(qua), check.names = FALSE)

d_est <- rbind(d_est,d_est_POST_II)

# For Pinball loss
d_est_HLM_STD <- d_est

# ===
# 95% Confidence Interval

qua <- apply(yp_ms, 2, quantile, probs=c(0.025, 0.15, 0.50, 0.85, 0.975))

d_est <- data.frame(X = double(),
                    '2.5%'= double(),
                    '15%'= double(),
                    '50%'= double(),
                    '85%'= double(),
                    '97.5%'= double(),
                    stringsAsFactors = FALSE,
                    check.names = FALSE)

# Appending Quantiles

for (q in seq(1, Ta, by = 1)) { # Note sequence is inclusive, i.e. 0.4 and 1 in range
  quant <- rep(df_train_P[which(df_train_P$TIME_ID == q), ]$COST_NORM,5)
  new_row <- append(q/10,as.list(quant))
  d_est[nrow(d_est) + 1,] <- new_row
}

d_est_POST_95 <- data.frame(X=Xp, t(qua), check.names = FALSE)

d_est <- rbind(d_est,d_est_POST_95)

# PLOT: Generated quantities

p <- ggplot() +
  theme_bw(base_size=18) +
  geom_ribbon(data=d_est, aes(x=X, ymin=`2.5%`, ymax=`97.5%`), fill='darkblue', alpha=2/6) +
  geom_ribbon(data=d_est, aes(x=X, ymin=`15%`, ymax=`85%`), fill='darkblue', alpha=3/6) +
  geom_line(data=d_est, aes(x=X, y=`50%`), linewidth=1) +
  geom_point(data=df_test, aes(x=TIME_TAU, y=COST_NORM), shape=16, size=2.5) +
  geom_vline(xintercept=Ta/10, linetype='dashed') +
  coord_cartesian(xlim=c(0.1, 1)) +
  labs(x=TeX(r"(Earned-Value ($\tau)$)"), y='Normalised Cost (c)')
#labs(title=paste("Standard Multilevel - Project: ",project_ID),x=TeX(r"(Earned-Value ($\tau)$)"), y='Normalised Cost (c)')

p + scale_x_continuous(breaks=seq(0,1,by=0.1)) + scale_y_continuous(breaks=seq(0,1.25,by=0.25))

# ==============
# 8. Pinball Score
# ==============

#' @param alpha integer 1, 2, ... 99. Quantile level to calculate pinball loss score
#'   for.
#' @param y numeric. Observed value.
#' @param q numeric. Predicted value for alpha-quantile.
#'
#' @return Pinball loss score.
#' @export
#' 

pinball_loss <- function(alpha, y, q) {
  pl_df <- data.frame(alpha = alpha,
                      y = y,
                      q = q)
  
  pl_df <- pl_df %>%
    mutate(LOSS = ifelse(y>=q,
                      alpha/100 * (y-q),
                      (1-alpha/100) * (q-y)))
  
  return(pl_df$LOSS)
}

quant_vec <- c(17,33,50,67,83)
quant_vec_str <- c("17%","33%","50%","67%","83%")

# Dataframe LOSS

d_loss <- data.frame(TIME_ID = c((cutoff_TIME_ID+1):10),
                    stringsAsFactors = FALSE,
                    check.names = FALSE)

# Pinball Score AR2

d_est <- d_est_AR2

x <- c();
for (t in (cutoff_TIME_ID+1):10) {
  pinball <- 0
  y <- df_test[which(df_test$TIME_ID == t),]$COST_NORM
  for (i in 1:5) { # Five quantile levels for pinball loss
    alpha <- quant_vec[i]
    q <- d_est[which(d_est$X ==t),][[quant_vec_str[i]]]
    pinball <- pinball + pinball_loss(alpha,y,q)
  }
  x <- append(x,pinball)    
}

d_loss$AR2 <- x

# RCF

d_est <- d_est_RCF

x <- c();
for (t in (Ta+1):10) {
  pinball <- 0
  y <- df_test[which(df_test$TIME_ID == t),]$COST_NORM
  for (i in 1:5) { # Five quantile levels for pinball loss
    alpha <- quant_vec[i]
    q <- d_est[which(d_est$TIME_ID ==t),][[quant_vec_str[i]]]
    pinball <- pinball + pinball_loss(alpha,y,q)
  }
  x <- append(x,pinball)    
}

d_loss$RCF <- x

# Quantile Regression

d_est <- d_est_quant

x <- c();
for (t in (Ta+1):10) {
  pinball <- 0
  y <- df_test[which(df_test$TIME_ID == t),]$COST_NORM
  for (i in 1:5) { # Five quantile levels for pinball loss
    alpha <- quant_vec[i]
    q <- d_est[which(d_est$TIME_ID ==t),][[quant_vec_str[i]]]
    pinball <- pinball + pinball_loss(alpha,y,q)
  }
  x <- append(x,pinball)    
}

d_loss$QUANT <- x

# AR1

d_est <- d_est_AR1

x <- c();
for (t in (Ta+1):10) {
  pinball <- 0
  y <- df_test[which(df_test$TIME_ID == t),]$COST_NORM
  for (i in 1:5) { # Five quantile levels for pinball loss
    alpha <- quant_vec[i]
    q <- d_est[which(d_est$X ==t),][[quant_vec_str[i]]]
    pinball <- pinball + pinball_loss(alpha,y,q)
  }
  x <- append(x,pinball)    
}

d_loss$AR1 <- x

# Standard Multilevel

d_est <- d_est_HLM_STD

d_est$X <- as.integer(d_est$X*10)

d_est <- d_est[d_est$X %in% c(1,2,3,4,5,6,7,8,9,10), ]

x <- c();
for (t in (Ta+1):10) {
  pinball <- 0
  y <- df_test[which(df_test$TIME_ID == t),]$COST_NORM
  for (i in 1:5) { # Five quantile levels for pinball loss
    alpha <- quant_vec[i]
    q <- d_est[which(d_est$X ==t),][[quant_vec_str[i]]]
    pinball <- pinball + pinball_loss(alpha,y,q)
  }
  x <- append(x,pinball)    
}

d_loss$HLM_STD <- x

# RCF-Normalized table

d_loss_RCF_NORM <- (d_loss/d_loss$RCF-1)*100

df = subset(d_loss_RCF_NORM, select = -c(TIME_ID,RCF)) # TIME_ID, RCF and X columns

df$TIME_TAU = d_loss$TIME_ID/10

# Melt for plot into long format

df <- melt(df,  id.vars = 'TIME_TAU', variable.name = 'series')

p <- ggplot(df, aes(TIME_TAU, value,shape = series)) +  
  geom_point(size=3) +
  geom_hline(yintercept=0, linetype='dashed') +
  #geom_point(data = df %>% filter(ID == "C2015-30"), color = "black",shape=10,size=5) +
  theme_bw(base_size=22) + # Change font size of  
  labs(title=paste("Score (RCF ratio): ",project_ID),x=TeX(r"(Earned Value ($\tau$))"),y="") + 
  theme(legend.position = "bottom") + scale_x_continuous(breaks=seq(0.3,1,by=0.1)) + scale_y_continuous(breaks=seq(-80,80,by=40)) + scale_shape_discrete(name = NULL, labels = c("AR2", "Quant","AR1","Std.Multilevel")) 

p

# Export
ggsave(p, file='./home/fig.png', dpi=300, w=5, h=3)

write.csv(df, '.home/df')

