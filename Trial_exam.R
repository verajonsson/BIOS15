library(tidyverse)
library(glmmTMB)
library(MuMIn)
library(performance)
library(DHARMa)
library(scales)


#Import data
dat <- read.table("penstemon-2.txt", header = T)

#Remove rows with NAs (if there are any)
dat <- na.omit(dat)


#Overview of correlations between continuous variables in the dataset
pairs(dat[, 3:12], panel = panel.smooth)

#Get some summary statistics
dat |> 
  summarise(mean(flowers), min(flowers), max(flowers), sd(flowers),
            mean(height), min(height), max(height), sd(height),
            n_distinct(Pop), n_distinct(Block))


#Coverting population to a factor and choosing the levels
dat$Pop <- factor(dat$Pop, levels = c("TH", "NR", "WF"))



#Fit model
m <- glmmTMB(flowers ~ height * Pop + (1|Block), family = "poisson", data = dat)

#Check for overdispersion
check_overdispersion(m) #overdispersion detected -> using negative binomial instead


#Model selection
m1 <- glmmTMB(flowers ~ height * Pop + (1|Block), family = "nbinom2", data = dat)
m2 <- glmmTMB(flowers ~ height + Pop + (1|Block), family = "nbinom2", data = dat)
m3 <- glmmTMB(flowers ~ Pop + (1|Block), family = "nbinom2", data = dat)
m4 <- glmmTMB(flowers ~ 1, family = "nbinom2", data = dat) #null model

#Compare AICs
AIC(m1, m2, m3, m4) #m2 has lowest AIC

#r squared for the two models with lowest AIC
# r.squaredGLMM(m1)
r.squaredGLMM(m2)


#Check assumptions for m2
res_m2 <- simulateResiduals(m2, simulateREs = "user-specified")
plot(res_m2)
testOutliers(res_m2)


#Variance component analysis
m2_0 <- glmmTMB(flowers ~ 1 + (1|Block), family = "nbinom2", data = dat)
VarCorr(m2_0)

VarAmongGroups <- attr(VarCorr(m2_0)$cond$Block, "stddev")^2
VarWithinGroups <- attr(VarCorr(m2_0)$cond, "sc")^2

#% of variance in flowers explained by block
VarAmongGroups/(VarAmongGroups+VarWithinGroups)*100 


#Summary statistics for chosen model
summary(m2)

#I also ran the model and got the model summary without first converting to factor and
#choosing the specific levels of the populations. By doing that I could get the differences 
#in intercept between all three populations.



#Plotting

#Create separate data frames for each population
df_pop1 <- data.frame(height = seq(min(dat$height), max(dat$height), length.out = 26),
                      Pop = dat$Pop[dat$Pop %in% "TH"])

df_pop2 <- data.frame(height = seq(min(dat$height), max(dat$height), length.out = 32),
                      Pop = dat$Pop[dat$Pop %in% "WF"])

df_pop3 <- data.frame(height = seq(min(dat$height), max(dat$height), length.out = 30),
                      Pop = dat$Pop[dat$Pop %in% "NR"])


#Predicting the corresponding y values for the three different data frames
#while setting the random effects to 0
y_hat1 <- predict(m2, newdata = df_pop1, type = "response", re.form = NA, se.fit = T)
y_hat2 <- predict(m2, newdata = df_pop2, type = "response", re.form = NA, se.fit = T)
y_hat3 <- predict(m2, newdata = df_pop3, type = "response", re.form = NA, se.fit = T)


#Calculate 95% CI
ci_1 <- data.frame(lower = y_hat1$fit - 1.96 * y_hat1$se.fit, upper = y_hat1$fit + 1.96 * y_hat1$se.fit)
ci_2 <- data.frame(lower = y_hat2$fit - 1.96 * y_hat2$se.fit, upper = y_hat2$fit + 1.96 * y_hat2$se.fit)
ci_3 <- data.frame(lower = y_hat3$fit - 1.96 * y_hat3$se.fit, upper = y_hat3$fit + 1.96 * y_hat3$se.fit)


#Saving the plot
png("Flowers_plot.png", width = 6, height = 5, units = "in", res = 300)


#Increasing the left margin to fit the y-label
par(mar = c(5.1, 5, 4.1, 2.1))


#Plot the graph window itself and the individual data points
plot(dat$height, dat$flowers, las = 1, 
     xlab = "Plant height (cm)", ylab = "Number of flowers",
     col = alpha("black", 0.4),
     cex.lab = 1.8, cex.axis = 1.8)

#Plot the predicted lines for each population
lines(df_pop1$height, y_hat1$fit, col = "#0072B2", lwd = 3)
lines(df_pop2$height, y_hat2$fit, col = "#009E73", lwd = 3)
lines(df_pop3$height, y_hat3$fit, col = "black", lwd = 3)

#Add confidence intervals
lines(df_pop1$height, ci_1$lower, col = alpha("#0072B2", 0.4), lwd = 2, lty = "dashed")
lines(df_pop1$height, ci_1$upper, col = alpha("#0072B2", 0.4), lwd = 2, lty = "dashed")
lines(df_pop2$height, ci_2$lower, col = alpha("#009E73", 0.4), lwd = 2, lty = "dashed")
lines(df_pop2$height, ci_2$upper, col = alpha("#009E73", 0.4), lwd = 2, lty = "dashed")
lines(df_pop3$height, ci_3$lower, col = alpha("black", 0.4), lwd = 2, lty = "dashed")
lines(df_pop3$height, ci_3$upper, col = alpha("black", 0.4), lwd = 2, lty = "dashed")

#Add a legend
legend("topleft",
       legend = c("TH", "WF", "NR"),
       col = c("#0072B2", "#009E73", "black"),
       lwd = c(3, 3),
       bty = "n",
       cex = 1.8)


dev.off()

