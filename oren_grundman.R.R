ames <- read.csv("Ames_Housing.csv")
getwd()

# Question 1 --------------------------------------------------------------

table(ames$fireplaces> 0)
q1 <- sum(ames$fireplaces>0) > sum(ames$fireplaces==0)

# Question 2 --------------------------------------------------------------

q2a <- unique(ames$yr_sold)
q2a
q2b <- table(ames$yr_sold)
q2b
table_2010 <- table(ames$yr_sold==2010, ames$mo_sold)
table_2010
q2c<-" as we see in table_2010 , there are  no sales after july in 2010, explaing why less sales in 2010."

# Question 3 --------------------------------------------------------------
ames_2010 <- ames[ames$yr_sold == 2010, ]
ames_2010_sorted <- ames_2010[order(ames_2010$lot_area, decreasing = TRUE), ]
ames_2010_top20 <- ames_2010_sorted[1:20, ]
reg_shaped <- ames_2010_top20[ames_2010_top20$lot_shape == "Reg", ]
mean_reg <- mean(reg_shaped$lot_area)
irreg_shaped <- ames_2010_top20[ames_2010_top20$lot_shape != "Reg", ]
mean_iireg <- mean(irreg_shaped$lot_area)
q3 <- mean_iireg > mean_reg

# Question 4 --------------------------------------------------------------
ames_sorted_area <- ames[order(ames$lot_area, decreasing = TRUE), ]
ames_top10_area <- ames_sorted_area[1:10, ]  
ames_sorted_ground_living <- ames[order(ames$gr_liv_area, decreasing = TRUE),]
ames_top10_ground_living<-ames_sorted_ground_living[1:10, ]
q4 <- nrow(merge(ames_top10_ground_living,ames_top10_area))

# Question 5 --------------------------------------------------------------
ames$has_pool <- ames$pool_area != 0 
ames_have_pools <- ames[ames$has_pool == TRUE, ]
q5c<- sum(ames_have_pools$sale_price)
impressive_pool<-(ames_have_pools$pool_qc == "Gd" | ames_have_pools$pool_qc == "Ex") & (ames_have_pools$pool_area >= 500) & (ames_have_pools$pool_area >= ames_have_pools$gr_liv_area * 0.1)
ames_have_pools$pool_impresivness <- impressive_pool == TRUE
impresive_pools <- ames_have_pools[ames_have_pools$pool_impresivness == TRUE, ]
mean_impressive_price <- mean(impresive_pools$sale_price)
unimpresive_pools <- ames_have_pools[ames_have_pools$pool_impresivness!= TRUE, ]
mean_unimpressive_price <- mean(unimpresive_pools$sale_price)
q5e <- mean_impressive_price > mean_unimpressive_price
q5f <- max(impresive_pools$year_built) - min(impresive_pools$year_built)

# Question 6 --------------------------------------------------------------
points_garage <- ames$garage_area >= 500 
points_no_garage <- ames$garage_area == 0
points_kitchen <- (ames$kitchen_qual == "Gd") | (ames$kitchen_qual == "Ex")
points_fence <- !is.na(ames$fence)
points_bsmt_full_bath <- ames$bsmt_full_bath >= 1
points_no_bsmt <- ames$total_bsmt_sf == 0
points_price <- ames$sale_price <= 200000
ames$points <- (points_garage* 2) + (points_no_garage* -2) +(points_kitchen)+(points_fence)+(points_bsmt_full_bath* 2)+ (points_no_bsmt * -3) + (points_price)
most_points<- ames[ames$points == max(ames$points), ]
q6 <- nrow(most_points)
q6

# Question 7 --------------------------------------------------------------
ames_more_cars <- ames[ames$garage_cars > ames$bedroom_abv_gr, ]
q7 <- mean(ames$sale_price) < mean(ames_more_cars$sale_price)

# Question 8 --------------------------------------------------------------
ames$electrical[ames$electrical == "SBrkr"] <- "Standard Circuit Breakers & Romex"
ames$electrical[ames$electrical == "FuseA"] <- "Fuse Box over 60 AMP and all Romex wiring (Average)"
ames$electrical[ames$electrical == "FuseF"] <- "60 AMP Fuse Box and mostly Romex wiring (Fair)"
ames$electrical[ames$electrical == "FuseP"] <- "60 AMP Fuse Box and mostly knob & tube wiring (poor)"
ames$electrical[ames$electrical == "Mix"] <- "Mixed"
q8<- table(ames$electrical)
q8
# Question 9 --------------------------------------------------------------
ames_N_A <- ames[is.na(ames$mas_vnr_area)==TRUE, ]
q9a<- nrow(ames_N_A)
ames_not_N_A <- ames[is.na(ames$mas_vnr_area)==FALSE, ]
q9b <- mean(ames_not_N_A$mas_vnr_area)

# Question 10 -------------------------------------------------------------
ames_positive_misc_val <- ames[ames$misc_val > 0, ]
q10a <- nrow(ames_positive_misc_val)

table_misc_freq <- table(ames_positive_misc_val$misc_feature)
rarest_count <- min(table_misc_freq)
q10b <- names(table_misc_freq)[table_misc_freq == rarest_count]

asked_data <- subset(ames_positive_misc_val, misc_feature != "Shed", select = c("lot_area", "sale_price", "sale_type", "yr_sold"))
write.csv(asked_data, "ames_asked_data.csv", row.names = FALSE)
getwd()
# "C:/Users/Oren Grundman/Documents/R/H.W 2 R/ames_asked_data.csv"
