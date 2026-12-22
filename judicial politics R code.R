install.packages(c("sandwich", "lmtest"))
library(sandwich)
library(lmtest)
newspaper_data <- read.csv("coding1.csv")
head(newspaper_data)
str(newspaper_data)
newspaper_data <- subset(newspaper_data, relevance == 1)
newspaper_data$hostile <- newspaper_data$hostility == 1
hostility_by_year <- aggregate(hostile ~ Year, data = newspaper_data, FUN = mean)
hostility_by_year
hostility_by_year$Year <- hostility_by_year$Year + 1 #here I am adding one year to the newspaper's to bring it in line with court rulings
hostility_by_year
names(hostility_by_year)[names(hostility_by_year) == "hostile"] <- "hostility_lag"
load("judgments.Rda")
judgments <- subset(judgments, Importance.Level != "3" & violationOrNoViolation == 1 & Judgment.Date >= ("1998-11-01"))
nrow(judgments)
court_data <- subset(judgments, ConDem == 1)
nrow(court_data)
sum(court_data$UK)
combined <- merge(court_data, hostility_by_year, by.x = "year", by.y = "Year")
nrow(combined)
head(combined$hostility_lag)
model <- lm(ViolationRuling ~ UK + UK:hostility_lag + factor(year), data = combined)
summary(model)
model2 <- lm(ViolationRuling ~ UK + UK:hostility_lag + factor(year) + BacklashTimevarying + GrandChamberJudgment +
               Importance1 + Importance2 + prisoner + refugee + article3dummy + article5dummy + article6dummy + article8dummy +
               medianJudge, data = combined)
summary(model2)
#cluster by country
coeftest(model, vcov = vcovCL, cluster = ~respondent_1)
summary(model2)
coeftest(model2, vcov = vcovCL, cluster = ~respondent_1)

#cluster by year
coeftest(model, vcov = vcovCL, cluster = ~year)
coeftest(model2, vcov = vcovCL, cluster = ~year)

# as a robustness check, I am removing the 9 countries which have criticised the courts, to compare the UK against consolidated democracies which were not critics of the court
combined_robust <- subset(combined, !respondent_1 %in% c("Denmark", "Malta", "Netherlands", "Italy", "Switzerland", "Portugal", "Ireland", "Spain", "Sweden"))

nrow(combined_robust)
sum(combined_robust$respondent_1 == "Italy")
model3 <-lm(ViolationRuling ~ UK + UK:hostility_lag + factor(year) + BacklashTimevarying + GrandChamberJudgment +
              Importance1 + Importance2 + prisoner + refugee + article3dummy + article5dummy + article6dummy + article8dummy +
              medianJudge, data = combined_robust)
coeftest (model3, vcov = vcovCL, cluster = ~year)
png("hostilitygraph.png")
plot(hostility_by_year$Year - 1, hostility_by_year$hostility_lag, type = "b",
     xlab = "Year",
     ylab = "Share of Hostile News Articles",
     main = "hostility by Year",
     xlim = c(1998, 2019))
abline(v=c(2005,2011, 2012, 2015), lty = 2)
dev.off()
write.csv(hostility_by_year, "hostility_by_year.csv", row.names = FALSE)
getwd()
nobs(model3)
