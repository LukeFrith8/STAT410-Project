################## Stat 410 Term Project R Code ################################


data <- read.csv("season-2526.csv")

head(data, n = 10)

dim(data)

names(data)


# Create total goals per match
data$TotalGoals <- data$FTHG + data$FTAG

head(data[, c("Date", "HomeTeam", "AwayTeam",
             "FTHG", "FTAG", "TotalGoals")])



################## True Population Statistics ##################################

sum(is.na(data$TotalGoals))

N <- nrow(data)

# True population mean
Ybar <- mean(data$TotalGoals)

# Population variance 
Sy2 <- var(data$TotalGoals)

# Population standard deviation
Sy <- sd(data$TotalGoals)

N
Ybar
Sy2
Sy

# Summary statistics
summary(data$TotalGoals)

# Frequency table
table(data$TotalGoals)

# Histogram
hist(data$TotalGoals,
     main = "Distribution of Total Goals per Match",
     xlab = "Total Goals",
     ylab = "Number of Matches",
     col = "lightblue",
     breaks = seq(-0.5, max(data$TotalGoals) + 0.5, by = 1))




data$Date <- as.Date(data$Date)

# Verify chronological ordering
is.unsorted(data$Date)

# Check for duplicate matches
sum(duplicated(data[, c("HomeTeam", "AwayTeam")]))

# Create match number
data$MatchNumber <- 1:N

# Create day of week variable
data$Day <- weekdays(data$Date)

################## Simple Random Sampling Baseline #############################

n_1 <- 38
V_srs_38 = (1-n_1/N)*Sy2/n_1
V_srs_38

n_2 <- 76
V_srs_76 = (1-n_2/N)*Sy2/n_2
V_srs_76


################## Systematic Sampling and Periodicity #########################

# Plot total goals against chronological match number

plot(data$MatchNumber, data$TotalGoals,
     type = "l",
     main = "Total Goals by Match Number",
     xlab = "Match Number",
     ylab = "Total Goals per Match",
     col = "steelblue")

abline(h = Ybar, col = "red", lty = 2, lwd = 2)

legend("topright",
       legend = "Population Mean",
       col = "red",
       lty = 2,
       lwd = 2)


# Examine autocorrelation in total goals

acf(data$TotalGoals,
    lag.max = 40,
    main = "Autocorrelation of Total Goals")

abline(v = c(5, 10), col = "red", lty = 2)






# Systematic sampling with k = 10

k = 10
n = N/k

# Calculate the mean for each possible systematic sample
sys_means_10 = sapply(1:k, function(r) {
  mean(data$TotalGoals[seq(r, N, by = k)])
})

# Summary of all possible systematic samples
sys_summary_10 = data.frame(
  Random_Start = 1:k,
  Sample_Mean = sys_means_10,
  Error = sys_means_10 - Ybar
)

sys_summary_10

# Verify unbiasedness
mean(sys_means_10)

# Exact systematic sampling variance
V_sys_10 = mean((sys_means_10 - Ybar)^2)

V_sys_10


# Plot means of all possible systematic samples
barplot(sys_means_10,
        names.arg = 1:10,
        main = "Systematic Sample Means (k = 10)",
        xlab = "Random Starting Position",
        ylab = "Sample Mean",
        col = "lightblue",
        ylim = c(0, 3.6))

abline(h = Ybar, col = "red", lty = 2, lwd = 2)

legend("topright",
       legend = "Population Mean",
       col = "red",
       lty = 2,
       lwd = 2)

# Percentage reduction relative to SRS
100*(1-V_sys_10/V_srs_38)





# Systematic sampling with k = 5

k = 5
n = N/k

# Calculate the mean for each possible systematic sample
sys_means_5 = sapply(1:k, function(r) {
  mean(data$TotalGoals[seq(r, N, by = k)])
})

# Summary of all possible systematic samples
sys_summary_5 = data.frame(
  Random_Start = 1:k,
  Sample_Mean = sys_means_5,
  Error = sys_means_5 - Ybar
)

sys_summary_5

# Verify unbiasedness
mean(sys_means_5)

# Exact systematic sampling variance
V_sys_5 = mean((sys_means_5 - Ybar)^2)

V_sys_5

# SRS variance for n = 76
V_srs_76 = (1-n/N)*Sy2/n

V_srs_76

# Percentage reduction relative to SRS
100*(1-V_sys_5/V_srs_76)


# Plot means of all possible systematic samples

barplot(sys_means_5,
        names.arg = 1:5,
        main = "Systematic Sample Means (k = 5)",
        xlab = "Random Starting Position",
        ylab = "Sample Mean",
        col = "lightblue",
        ylim = c(0, 3.6))

abline(h = Ybar, col = "red", lty = 2, lwd = 2)

legend("topright",
       legend = "Population Mean",
       col = "red",
       lty = 2,
       lwd = 2)




# Position within each block of 10 matches
data$Position = ((data$MatchNumber - 1) %% 10) + 1

head(data[, c("MatchNumber", "Date", "Day",
              "Position", "TotalGoals")], 20)



# Frequency of each day by match position
position_day = table(data$Position, data$Day)

position_day

# Percentage distribution of days within each position
round(100 * prop.table(position_day, margin = 1), 1)



par(mar = c(5, 4, 4, 8))

# Stacked barplot of day-of-week distribution by position
barplot(t(prop.table(position_day, margin = 1)),
        main = "Day of Week by Match Position",
        xlab = "Position within Block of 10",
        ylab = "Proportion of Matches",
        col = rainbow(7),
        legend.text = TRUE,
        args.legend = list(x = "topright",
                           inset = c(-0.25, 0),
                           xpd = TRUE,
                           cex = 0.7,
                           bty = "n"))

par(mar = c(5, 4, 4, 2) + 0.1)


# Expected mean based solely on day-of-week composition
day_based_means = as.vector(
  prop.table(position_day, margin = 1) %*% day_summary$Mean
)

# Compare actual means with day-based means
position_comparison = data.frame(
  Position = 1:10,
  Actual_Mean = sys_means_10,
  Day_Based_Mean = day_based_means
)

position_comparison




################## Stratification Analysis #######################################


# Initial stratification: Early, Middle and Late season

early = data$TotalGoals[1:127]
middle = data$TotalGoals[128:254]
late = data$TotalGoals[255:380]

goals_strata = list(Early = early,
                    Middle = middle,
                    Late = late)

# Summary statistics for each stratum
strata_summary = data.frame(
  Size = sapply(goals_strata, length),
  Mean = sapply(goals_strata, mean),
  Variance = sapply(goals_strata, var),
  SD = sapply(goals_strata, sd)
)

strata_summary

# Boxplot comparing season periods
boxplot(goals_strata,
        main = "Total Goals by Season Period",
        xlab = "Season Period",
        ylab = "Total Goals per Match",
        col = c("lightblue", "lightgreen", "lightyellow"))

abline(h = Ybar, col = "red", lty = 2, lwd = 2)


# Alternative stratification: Day of the week

data$Day = weekdays(data$Date)

day_strata = split(data$TotalGoals, data$Day)
day_strata

# Summary statistics for each stratum
day_summary = data.frame(
  Size = sapply(day_strata, length),
  Mean = sapply(day_strata, mean),
  Variance = sapply(day_strata, var),
  SD = sapply(day_strata, sd)
)

day_summary

# Boxplot comparing days of the week
boxplot(day_strata,
        main = "Total Goals by Day of the Week",
        xlab = "Day of the Week",
        ylab = "Total Goals per Match",
        col = "lightblue",
        las = 2)

abline(h = Ybar, col = "red", lty = 2, lwd = 2)


# Alternative stratification: Month

data$Month = format(data$Date, "%Y-%m")

month_strata = split(data$TotalGoals, data$Month)

# Summary statistics for each stratum
month_summary = data.frame(
  Size = sapply(month_strata, length),
  Mean = sapply(month_strata, mean),
  Variance = sapply(month_strata, var),
  SD = sapply(month_strata, sd)
)

month_summary


# Proportional allocation variance 
prop_var = function(n, N_h, S_h) {
  W_h = N_h/sum(N_h)
  (1-n/sum(N_h)) * (1/n) * sum(W_h*S_h^2)
}


n = 38

# SRS variance
V_srs = (1-n/N)*Sy2/n

# Season period variance
V_period = prop_var(n,
                    strata_summary$Size,
                    strata_summary$SD)

# Day-of-week variance
V_day = prop_var(n,
                 day_summary$Size,
                 day_summary$SD)

# Month variance
V_month = prop_var(n,
                   month_summary$Size,
                   month_summary$SD)

# Compare sampling variances
variance_comparison = data.frame(
  Design = c("SRS", "Season Period", "Day of Week", "Month"),
  Variance = c(V_srs, V_period, V_day, V_month)
)

# Percentage reduction in variance relative to SRS
variance_comparison$Reduction =
  100*(1-variance_comparison$Variance/V_srs)

variance_comparison


# Final stratifying variable: Day of the week

# Population sizes, weights and standard deviations
N_h_day = sapply(day_strata, length)
W_h_day = N_h_day/N
S_h_day = sapply(day_strata, sd)

# Proportional allocation
n = 38
n_h_day = n*N_h_day/N

# Round sample sizes
n_h_day_round = round(n_h_day)

# Allocation summary
allocation_summary = data.frame(
  Population_Size = N_h_day,
  Proportional_Allocation = n_h_day,
  Rounded_Allocation = n_h_day_round
)

allocation_summary

# Verify total sample size
sum(n_h_day_round)

# Exact stratified sampling variance
V_day_exact = sum(W_h_day^2 *
                    (1-n_h_day_round/N_h_day) *
                    S_h_day^2/n_h_day_round)

V_day_exact

# Percentage reduction relative to SRS
100*(1-V_day_exact/V_srs)



# Stratified sampling with n = 76
n = 76

# Proportional allocation
n_h_day_76 = n*N_h_day/N

# Round sample sizes
n_h_day_round_76 = round(n_h_day_76)

n_h_day_76
n_h_day_round_76
sum(n_h_day_round_76)

# Exact stratified sampling variance
V_day_exact_76 = sum(W_h_day^2 *
                       (1-n_h_day_round_76/N_h_day) *
                       S_h_day^2/n_h_day_round_76)

V_day_exact_76

# Percentage reduction relative to SRS
100*(1-V_day_exact_76/V_srs_76)

################## Final Sampling Variance Comparison #########################


final_comparison = data.frame(
  Sample_Size = c(38, 38, 38, 76, 76, 76),
  Design = rep(c("SRS", "Stratified", "Systematic"), 2),
  Variance = c(V_srs, V_day_exact, V_sys_10,
               V_srs_76, V_day_exact_76, V_sys_5)
)

# Corresponding SRS variances
SRS_baseline = rep(c(V_srs, V_srs_76), each = 3)

# Percentage reduction relative to SRS
final_comparison$Reduction =
  100*(1-final_comparison$Variance/SRS_baseline)

final_comparison




variance_matrix = matrix(final_comparison$Variance,
                         nrow = 3)

rownames(variance_matrix) = c("SRS", "Stratified", "Systematic")
colnames(variance_matrix) = c("n = 38", "n = 76")

# Grouped barplot
barplot(variance_matrix,
        beside = TRUE,
        main = "Comparison of Sampling Design Variances",
        xlab = "Sample Size",
        ylab = "Exact Sampling Variance",
        col = c("steelblue", "lightgreen", "orange"),
        ylim = c(0, 0.12),
        legend.text = TRUE,
        args.legend = list(x = "topright"))


abline(h = seq(0, 0.12, by = 0.02),
       col = "lightgray",
       lty = 1)


barplot(variance_matrix,
        beside = TRUE,
        col = c("steelblue", "lightgreen", "orange"),
        add = TRUE,
        axes = FALSE,
        axisnames = FALSE)














