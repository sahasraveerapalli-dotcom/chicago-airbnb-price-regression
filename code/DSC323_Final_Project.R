# =============================================================================
# DSC 323 Final Project: Predicting Chicago Airbnb Nightly Prices
# Sahasra Veerapalli



library(car)       
library(leaps)    
library(glmnet)    
library(corrplot)  

dir.create("figures", showWarnings = FALSE)   # folder for saved plots


# Load the data 
raw <- read.csv("listings.csv", stringsAsFactors = FALSE)
dim(raw)            


# Build the variables 

price <- as.numeric(gsub("[$,]", "", raw$price))
summary(price)      


bath_text <- tolower(raw$bathrooms_text)
bathrooms <- suppressWarnings(as.numeric(sub(" .*", "", bath_text)))
bathrooms[grepl("half-bath", bath_text)] <- 0.5
shared_bath <- as.integer(grepl("shared", bath_text))


loop_lat <- 41.8819; loop_lon <- -87.6278
rad  <- pi / 180
a    <- sin((raw$latitude - loop_lat) * rad / 2)^2 +
        cos(loop_lat * rad) * cos(raw$latitude * rad) *
        sin((raw$longitude - loop_lon) * rad / 2)^2
dist_km <- 2 * 6371 * asin(sqrt(a))

# 2d. Room type: Hotel and Shared rooms are rare -> "Other"
#     Base level = Entire
room_type <- ifelse(raw$room_type == "Entire home/apt", "Entire",
             ifelse(raw$room_type == "Private room", "Private", "Other"))
room_type <- factor(room_type, levels = c("Entire", "Private", "Other"))

# Property type: 43 types -> 3 groups and Base level = Apartment/Condo
pt <- tolower(raw$property_type)
prop_group <- ifelse(grepl("hotel|hostel|bed and breakfast|aparthotel", pt), "Hotel/B&B",
              ifelse(grepl("home|house|townhouse|bungalow|cottage|villa|guest suite", pt), "House",
                     "Apartment/Condo"))
prop_group <- factor(prop_group, levels = c("Apartment/Condo", "House", "Hotel/B&B"))

# Amenities: keep count, and make 0/1 dummies 
amen <- tolower(raw$amenities)
n_amenities <- lengths(regmatches(raw$amenities, gregexpr('"[^"]+"', raw$amenities)))
has <- function(word) as.integer(grepl(word, amen))

# Put everything in a data frame
df <- data.frame(
  price, accommodates = raw$accommodates, bedrooms = raw$bedrooms, beds = raw$beds,
  bathrooms, shared_bath, room_type, prop_group, dist_km,
  host_years        = raw$hosts_time_as_host_years + raw$hosts_time_as_host_months / 12,
  host_listings     = raw$host_listings_count,
  superhost         = as.integer(raw$host_is_superhost == "t"),
  identity_verified = as.integer(raw$host_identity_verified == "t"),
  licensed          = as.integer(!is.na(raw$license) & raw$license != ""),
  minimum_nights    = raw$minimum_nights,
  availability_365  = raw$availability_365,
  number_of_reviews = raw$number_of_reviews,
  reviews_per_month = raw$reviews_per_month,
  rating        = raw$review_scores_rating,
  accuracy      = raw$review_scores_accuracy,
  cleanliness   = raw$review_scores_cleanliness,
  checkin       = raw$review_scores_checkin,
  communication = raw$review_scores_communication,
  location_score = raw$review_scores_location,
  value_score   = raw$review_scores_value,
  n_amenities,
  pool = has("pool"), hot_tub = has("hot tub"), gym = has("gym"),
  free_parking = has("free parking|free street parking"), dishwasher = has("dishwasher"),
  self_checkin = has("self check-in"), pets_allowed = has("pets allowed"),
  view = has("city skyline view|lake view|water view")
)
dim(df)            


# Clean the data 
nrow(df)                                                
df <- df[!is.na(df$price), ];                 nrow(df)  
df <- df[df$price <= 2000, ];                 nrow(df)  
df <- df[!is.na(df$bathrooms) & df$bathrooms <= 8, ]; nrow(df)  
df <- df[!is.na(df$beds) & !is.na(df$bedrooms) & !is.na(df$minimum_nights), ]; nrow(df)  
df <- df[!duplicated(df), ];                  nrow(df)  

# Missing review scores = listing has no reviews yet.

df$no_reviews <- as.integer(is.na(df$rating))
sum(df$no_reviews)                                      # 870
for (v in c("rating", "accuracy", "cleanliness", "checkin",
            "communication", "location_score", "value_score")) {
  df[[v]][is.na(df[[v]])] <- median(df[[v]], na.rm = TRUE)
}
df$reviews_per_month[is.na(df$reviews_per_month)] <- 0
sum(is.na(df))                                         


# Explore the data 

# Min, Q1, Median, Mean, Q3, Max)
summary(df[, c("price", "accommodates", "bedrooms", "bathrooms", "dist_km",
               "host_listings", "minimum_nights", "number_of_reviews", "rating", "n_amenities")])

#Histograms of the quantitative variables
png("figures/fig01_histograms.png", width = 1500, height = 1100, res = 140)
par(mfrow = c(3, 3), mar = c(4, 4, 2.5, 1))
for (v in c("price", "accommodates", "bedrooms", "bathrooms", "dist_km",
            "n_amenities", "rating", "host_years", "minimum_nights")) {
  hist(df[[v]], breaks = 30, col = "steelblue", border = "white", main = v, xlab = "")
}
dev.off()


png("figures/fig02_price_vs_logprice.png", width = 1400, height = 560, res = 140)
par(mfrow = c(1, 2), mar = c(4.5, 4, 2.5, 1))
hist(df$price, breaks = 40, col = "steelblue", border = "white", main = "Price", xlab = "$ per night")
hist(log(df$price), breaks = 40, col = "steelblue", border = "white", main = "log(Price)", xlab = "log($ per night)")
dev.off()


table(df$room_type)
round(prop.table(table(df$room_type)) * 100, 1)
tapply(df$price, df$room_type, median)
table(df$prop_group)
round(prop.table(table(df$prop_group)) * 100, 1)
tapply(df$price, df$prop_group, median)

dummies <- c("superhost", "identity_verified", "licensed", "shared_bath", "pool", "hot_tub",
             "gym", "free_parking", "dishwasher", "self_checkin", "pets_allowed", "view")
round(colMeans(df[, dummies]) * 100, 1)           # % of listings with each feature

png("figures/fig03_barplot.png", width = 1100, height = 800, res = 140)
par(mar = c(4.5, 9, 2.5, 1))
barplot(sort(colMeans(df[, dummies]) * 100), horiz = TRUE, las = 1, col = "steelblue",
        border = NA, xlim = c(0, 100), xlab = "% of listings", main = "Share of listings with each feature")
dev.off()

png("figures/fig04_pies.png", width = 1400, height = 700, res = 140)
par(mfrow = c(1, 2), mar = c(1, 1, 2.5, 1))
pie(table(df$room_type), main = "Room type", col = c("steelblue", "orange", "grey"))
pie(table(df$prop_group), main = "Property group", col = c("steelblue", "orange", "grey"))
dev.off()


png("figures/fig05_scatter.png", width = 1500, height = 1000, res = 140)
par(mfrow = c(2, 3), mar = c(4.5, 4.5, 2, 1))
for (v in c("accommodates", "bedrooms", "bathrooms", "dist_km", "n_amenities", "rating")) {
  plot(df[[v]], log(df$price), pch = 16, cex = 0.3, col = rgb(0, 0, 0, 0.2),
       xlab = v, ylab = "log(price)", main = v)
}
dev.off()

png("figures/fig06_box_roomtype.png", width = 900, height = 700, res = 140)
boxplot(log(price) ~ room_type, data = df, col = "lightblue", ylab = "log(price)",
        xlab = "Room type", main = "log(price) by room type")
dev.off()



df$log_price         <- log(df$price)
df$log_host_listings <- log(df$host_listings)
df$log_reviews       <- log(1 + df$number_of_reviews)   # +1 because of zeros
df$log_min_nights    <- log(df$minimum_nights)

df <- df[, !(names(df) %in% c("price", "host_listings", "number_of_reviews", "minimum_nights"))]
dim(df)       


set.seed(323)
train_rows <- sample(1:nrow(df), size = round(2/3 * nrow(df)))
train <- df[train_rows, ]
test  <- df[-train_rows, ]
nrow(train); nrow(test)

num_vars <- sapply(train, is.numeric)
cor_mat  <- cor(train[, num_vars])


r_y <- cor_mat[, "log_price"]
round(r_y[order(-abs(r_y))], 2)

high <- which(abs(cor_mat) > 0.7 & upper.tri(cor_mat), arr.ind = TRUE)
data.frame(var1 = rownames(cor_mat)[high[, 1]], var2 = colnames(cor_mat)[high[, 2]],
           r = round(cor_mat[high], 2))

png("figures/fig07_heatmap.png", width = 1500, height = 1500, res = 150)
corrplot(cor_mat, method = "color", type = "lower", order = "hclust", tl.cex = 0.7, tl.col = "black")
dev.off()


full_model <- lm(log_price ~ ., data = train)
vif(full_model)




rmse <- function(actual, predicted) sqrt(mean((actual - predicted)^2))

# n-fold cross-validation 
cv_rmse <- function(formula, data, k = 10) {
  set.seed(323)
  fold <- sample(rep(1:k, length.out = nrow(data)))
  errors <- numeric(nrow(data))
  for (i in 1:k) {
    fit  <- lm(formula, data = data[fold != i, ])
    pred <- predict(fit, newdata = data[fold == i, ])
    errors[fold == i] <- data$log_price[fold == i] - pred
  }
  sqrt(mean(errors^2))
}


evaluate <- function(name, model) {
  s <- summary(model)
  p <- s$coefficients[-1, 4]                       
  data.frame(model = name,
             terms = length(p),
             sig_t_tests = sum(p < 0.05),
             F_stat = round(s$fstatistic[1], 1),
             adj_R2 = round(s$adj.r.squared, 4),
             RMSE   = round(sqrt(mean(residuals(model)^2)), 4),
             CV_RMSE = round(cv_rmse(formula(model), train), 4),
             row.names = NULL)
}


residual_plots <- function(model, title, file = NULL) {
  if (!is.null(file)) png(file, width = 1650, height = 560, res = 140)
  par(mfrow = c(1, 3), mar = c(4.5, 4.5, 3, 1), oma = c(0, 0, 1.5, 0))
  s <- summary(model)$sigma
  plot(fitted(model), residuals(model), pch = 16, cex = 0.3, col = rgb(0, 0, 0, 0.25),
       xlab = "Predicted log(price)", ylab = "Residual", main = "Residuals vs predicted")
  abline(h = 0, col = "red", lwd = 2)
  abline(h = c(-2, 2) * s, col = "red", lty = 2)    # +/- 2s lines
  hist(residuals(model), breaks = 50, col = "steelblue", border = "white",
       xlab = "Residual", main = "Histogram of residuals")
  qqnorm(residuals(model), pch = 16, cex = 0.3, main = "Normal probability plot")
  qqline(residuals(model), col = "red", lwd = 2)
  mtext(title, outer = TRUE, font = 2)
  if (!is.null(file)) dev.off()
}


resid_z <- function(model) (residuals(model) - mean(residuals(model))) / sd(residuals(model))


pct_beyond_2s <- function(model) round(100 * mean(abs(resid_z(model)) > 2), 1)



squares <- "+ I(accommodates^2) + I(bedrooms^2) + I(bathrooms^2) + I(dist_km^2) +
             I(n_amenities^2) + I(rating^2) + I(host_years^2)"

inters  <- "+ room_type:accommodates + room_type:bedrooms + room_type:bathrooms +
             room_type:dist_km + room_type:rating + room_type:superhost +
             accommodates:bedrooms + bedrooms:bathrooms + accommodates:dist_km +
             dist_km:bedrooms + rating:log_reviews"

r1_first    <- lm(log_price ~ ., data = train)
r1_second   <- lm(as.formula(paste("log_price ~ .", squares)), data = train)
r1_inter    <- lm(as.formula(paste("log_price ~ .", inters)), data = train)
r1_complete <- lm(as.formula(paste("log_price ~ .", squares, inters)), data = train)

summary(r1_first)       # F-test on the last line, t-tests in the coefficient table

round1 <- rbind(evaluate("R1 First-order", r1_first),
                evaluate("R1 Second-order", r1_second),
                evaluate("R1 Interaction", r1_inter),
                evaluate("R1 Complete second-order", r1_complete))
round1

# Partial F-tests: do the added squared / interaction terms help?
anova(r1_first, r1_second)
anova(r1_first, r1_inter)

# Residual analysis (Module 7) for each Round 1 model
residual_plots(r1_first,    "Round 1: first-order",           "figures/fig08_r1_first.png")
residual_plots(r1_second,   "Round 1: second-order",          "figures/fig08_r1_second.png")
residual_plots(r1_inter,    "Round 1: interaction",           "figures/fig08_r1_inter.png")
residual_plots(r1_complete, "Round 1: complete second-order", "figures/fig08_r1_complete.png")
sapply(list(r1_first, r1_second, r1_inter, r1_complete), pct_beyond_2s)


# ---- STEP 8: Variable screening (Report section 7, Module 5) -----------------
# Screening uses the first-order model (Module 5: higher-order terms are not
# put into the screening list). 34 predictors = 36 terms with the dummies.
fwd  <- summary(regsubsets(log_price ~ ., data = train, nvmax = 36, method = "forward"))
bwd  <- summary(regsubsets(log_price ~ ., data = train, nvmax = 36, method = "backward"))
best <- summary(regsubsets(log_price ~ ., data = train, nvmax = 36, method = "exhaustive", really.big = TRUE))

# Best number of terms by Mallows' Cp (lowest Cp) and by adjusted R-squared (highest)
c(forward = which.min(fwd$cp), backward = which.min(bwd$cp), all_subsets = which.min(best$cp))
c(forward = which.max(fwd$adjr2), backward = which.max(bwd$adjr2), all_subsets = which.max(best$adjr2))

png("figures/fig10_screening.png", width = 1500, height = 600, res = 140)
par(mfrow = c(1, 2), mar = c(4.5, 4.5, 2.5, 1))
plot(best$adjr2, type = "b", pch = 16, cex = 0.7, xlab = "Number of terms",
     ylab = "Adjusted R-squared", main = "All subsets: adjusted R-squared")
abline(v = which.max(best$adjr2), lty = 2, col = "red")
plot(best$cp, type = "b", pch = 16, cex = 0.7, xlab = "Number of terms",
     ylab = "Mallows' Cp", main = "All subsets: Cp", log = "y")
abline(v = which.min(best$cp), lty = 2, col = "red")
dev.off()

# Terms chosen by each method at its lowest Cp
fwd_terms  <- names(which(fwd$which[which.min(fwd$cp), -1]))
bwd_terms  <- names(which(bwd$which[which.min(bwd$cp), -1]))
kept_terms <- names(which(best$which[which.min(best$cp), -1]))
setdiff(fwd_terms, kept_terms); setdiff(kept_terms, fwd_terms)   # forward vs all subsets
setdiff(bwd_terms, kept_terms); setdiff(kept_terms, bwd_terms)   # backward vs all subsets


kept_vars <- unique(sub("^room_type.*", "room_type", sub("^prop_group.*", "prop_group", kept_terms)))
kept_vars
length(kept_vars)
setdiff(names(train), c("log_price", kept_vars))     # the dropped variables


sq_list  <- trimws(strsplit(gsub("\n", " ", squares), "\\+")[[1]])[-1]
int_list <- trimws(strsplit(gsub("\n", " ", inters), "\\+")[[1]])[-1]
keep <- function(term) all(all.vars(as.formula(paste("~", term))) %in% kept_vars)
squares2 <- paste("+", paste(Filter(keep, sq_list), collapse = " + "))
inters2  <- paste("+", paste(Filter(keep, int_list), collapse = " + "))
squares2; inters2

base2 <- paste("log_price ~", paste(kept_vars, collapse = " + "))
r2_first    <- lm(as.formula(base2), data = train)
r2_second   <- lm(as.formula(paste(base2, squares2)), data = train)
r2_inter    <- lm(as.formula(paste(base2, inters2)), data = train)
r2_complete <- lm(as.formula(paste(base2, squares2, inters2)), data = train)

round2 <- rbind(evaluate("R2 First-order", r2_first),
                evaluate("R2 Second-order", r2_second),
                evaluate("R2 Interaction", r2_inter),
                evaluate("R2 Complete second-order", r2_complete))
round2
rbind(round1, round2)         # compare the two rounds

anova(r2_first, r2_complete)  # partial F test for higher-order terms
anova(r2_complete, r1_complete)  # partial F test for signifcance
residual_plots(r2_complete, "Round 2: complete second-order", "figures/fig11_r2_complete.png")
sapply(list(r2_first, r2_second, r2_inter, r2_complete), pct_beyond_2s)


x_train <- model.matrix(formula(r1_complete), data = train)[, -1]
x_test  <- model.matrix(formula(r1_complete), data = test)[, -1]
y_train <- train$log_price
y_test  <- test$log_price
ncol(x_train)                 # number of terms

set.seed(323)
folds <- sample(rep(1:10, length.out = nrow(x_train)))
ridge <- cv.glmnet(x_train, y_train, family = "gaussian", alpha = 0, foldid = folds)     
lasso <- cv.glmnet(x_train, y_train, family = "gaussian", alpha = 1, foldid = folds)     
elasticnet <- cv.glmnet(x_train, y_train, family = "gaussian", alpha = 0.5, foldid = folds) 

ridge$lambda.min; ridge$lambda.1se
lasso$lambda.min; lasso$lambda.1se
elasticnet$lambda.min; elasticnet$lambda.1se

cv_at <- function(fit, s) sqrt(fit$cvm[fit$lambda == fit[[s]]])
round(c(ridge_min = cv_at(ridge, "lambda.min"), ridge_1se = cv_at(ridge, "lambda.1se"),
        lasso_min = cv_at(lasso, "lambda.min"), lasso_1se = cv_at(lasso, "lambda.1se"),
        enet_min  = cv_at(elasticnet, "lambda.min"), enet_1se = cv_at(elasticnet, "lambda.1se")), 4)

coef(lasso, s = lasso$lambda.min)
coef(lasso, s = lasso$lambda.1se)
n_kept <- function(fit, s) sum(coef(fit, s = fit[[s]])[-1] != 0)
c(lasso_min = n_kept(lasso, "lambda.min"), lasso_1se = n_kept(lasso, "lambda.1se"),
  enet_min = n_kept(elasticnet, "lambda.min"), enet_1se = n_kept(elasticnet, "lambda.1se"))
lasso_coef <- coef(lasso, s = "lambda.min")
rownames(lasso_coef)[-1][lasso_coef[-1] == 0]   # terms Lasso (lambda.min) set to 0

png("figures/fig12_ridge_lasso.png", width = 1600, height = 1200, res = 140)
par(mfrow = c(2, 2), mar = c(4.5, 4.5, 4, 1))
plot(ridge$glmnet.fit, xvar = "lambda"); title("Ridge: coefficient paths (ridge trace)", line = 2.5)
plot(lasso$glmnet.fit, xvar = "lambda"); title("Lasso: coefficient paths", line = 2.5)
plot(ridge); title("Ridge: CV error vs log(lambda)", line = 2.5)
plot(lasso); title("Lasso: CV error vs log(lambda)", line = 2.5)
dev.off()

png("figures/fig12b_cv.png", width = 1800, height = 560, res = 150)
par(mfrow = c(1, 2), mar = c(4.5, 4.5, 3.5, 1))
plot(ridge); title("Ridge: CV error vs log(lambda)", line = 2.3)
plot(lasso); title("Lasso: CV error vs log(lambda)", line = 2.3)
dev.off()

plot(elasticnet)  


#Compare  models test set, pick final model -------
# (Report section 10, Module 5: the test set checks predictive capability)
test_r2 <- function(pred) 1 - sum((y_test - pred)^2) / sum((y_test - mean(y_test))^2)

all_lm <- list(r1_first, r1_second, r1_inter, r1_complete, r2_first, r2_second, r2_inter, r2_complete)
comparison <- rbind(round1, round2)
comparison$test_RMSE <- round(sapply(all_lm, function(m) rmse(y_test, predict(m, newdata = test))), 4)
comparison$test_R2   <- round(sapply(all_lm, function(m) test_r2(predict(m, newdata = test))), 4)
pen_fit <- list(ridge, ridge, lasso, lasso, elasticnet, elasticnet)
pen_s   <- c("lambda.min", "lambda.1se", "lambda.min", "lambda.1se", "lambda.min", "lambda.1se")
pen <- data.frame(model = c("R3 Ridge (min)", "R3 Ridge (1se)", "R3 Lasso (min)", "R3 Lasso (1se)",
                            "R3 Elastic net (min)", "R3 Elastic net (1se)"),
                  terms = mapply(n_kept, pen_fit, pen_s),
                  CV_RMSE = round(mapply(cv_at, pen_fit, pen_s), 4),
                  test_RMSE = round(mapply(function(f, s) rmse(y_test, predict(f, x_test, s = f[[s]])), pen_fit, pen_s), 4),
                  test_R2 = round(mapply(function(f, s) test_r2(predict(f, x_test, s = f[[s]])), pen_fit, pen_s), 4))
comparison[, c("model", "terms", "CV_RMSE", "test_RMSE", "test_R2")]
pen

# Final model 
final <- r2_complete
summary(final)

pred <- predict(final, newdata = test)
rmse(y_test, pred)                                          
test_r2(pred)                                               
median(abs(exp(y_test) - exp(pred)) / exp(y_test))         

# Residual analysis final model 
residual_plots(final, "Final model: residual analysis", "figures/fig13_final_resid.png")
pct_beyond_2s(final)                         
hist(resid_z(final), breaks = 100, main = "Z-scores of residuals", xlab = "Residual z-score")
durbinWatsonTest(final)                      
max(cooks.distance(final))                   

png("figures/fig16_plot_model.png", width = 1500, height = 1200, res = 140)
par(mfrow = c(2, 2))
plot(final, pch = 16, cex = 0.4)
dev.off()


png("figures/fig17_resid_vs_x.png", width = 1500, height = 1000, res = 140)
par(mfrow = c(2, 3), mar = c(4.5, 4.5, 2, 1))
for (v in c("accommodates", "bedrooms", "bathrooms", "dist_km", "n_amenities", "log_min_nights")) {
  plot(train[[v]], resid_z(final), pch = 16, cex = 0.3, col = rgb(0, 0, 0, 0.25),
       xlab = v, ylab = "Residual z-score", main = v)
  abline(h = c(-2, 0, 2), col = "red", lty = c(2, 1, 2))
}
dev.off()

png("figures/fig14_pred_vs_actual.png", width = 1000, height = 900, res = 140)
plot(exp(y_test), exp(pred), log = "xy", pch = 16, cex = 0.4, col = rgb(0.17, 0.43, 0.6, 0.4),
     xlab = "Actual price ($, log scale)", ylab = "Predicted price ($, log scale)",
     main = "Final model on the test set")
abline(0, 1, col = "red", lwd = 2)
dev.off()


round(100 * (exp(coef(final)) - 1), 1)

t_vals <- summary(r2_first)$coefficients[-1, "t value"]
round(sort(abs(t_vals), decreasing = TRUE), 1)

png("figures/fig15_importance.png", width = 1200, height = 1000, res = 140)
par(mar = c(4.5, 10, 3, 1))
tv <- sort(abs(t_vals))
barplot(tv, horiz = TRUE, las = 1, cex.names = 0.75, border = NA,
        col = ifelse(t_vals[names(tv)] > 0, "steelblue", "firebrick"),
        xlab = "|t value|", main = "Predictor importance (screened first-order model)")
legend("bottomright", c("Raises price", "Lowers price"), fill = c("steelblue", "firebrick"), bty = "n")
dev.off()


summary(r1_first)$coefficients["superhost", ]

f_sep <- as.formula(paste("log_price ~", paste(setdiff(kept_vars, "room_type"), collapse = " + ")))
m_entire  <- lm(f_sep, data = train[train$room_type == "Entire", ])
m_private <- lm(f_sep, data = train[train$room_type == "Private", ])
ce <- summary(m_entire)$coefficients
cp <- summary(m_private)$coefficients
terms <- rownames(cp)[-1]
data.frame(term = terms,
           entire_pct  = round(100 * (exp(unname(ce[match(terms, rownames(ce)), 1])) - 1), 1),
           entire_p    = signif(unname(ce[match(terms, rownames(ce)), 4]), 2),
           private_pct = round(100 * (exp(cp[terms, 1]) - 1), 1),
           private_p   = signif(cp[terms, 4], 2),
           row.names = NULL)
.
c(summary(m_entire)$adj.r.squared, summary(m_private)$adj.r.squared)
c(nrow(m_entire$model), nrow(m_private$model))
