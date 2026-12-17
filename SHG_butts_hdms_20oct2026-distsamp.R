library(unmarked); library(AICcmodavg)

# read in data and create unmarked frame
################################################################################
butts2 <- read.csv("./butts2024-26.csv") 

nrow(butts2)
head(butts2)
unique(butts2$practice)
butts2 <- subset(butts2, practice != "not_enrolled_in_NRCS")
butts2 <- subset(butts2, survey != "mo_priv022_v2_y2025") # Remove MO_022_02
butts2 <- subset(butts2, survey != "mo_priv010_v2_y2024") # Remove MO_010_02_24
butts2 <- subset(butts2, treated == "pre" | treated == "post")
nrow(butts2)

# missing flower values with mean
################################################################################
butts2$flowers[is.na(butts2$flowers)] <- mean(butts2$flowers, na.rm = TRUE)

# missing variables with mean
butts2$cloud[is.na(butts2$cloud)] <- mean(butts2$cloud, na.rm = TRUE)
butts2$wind[is.na(butts2$wind)] <- mean(butts2$wind, na.rm = TRUE)
butts2$mssr[is.na(butts2$mssr)] <- mean(butts2$mssr, na.rm = TRUE)
butts2$temp[is.na(butts2$temp)] <- mean(butts2$temp, na.rm = TRUE)


# prep data for unmarked frame
################################################################################
butt.obs <- as.matrix(butts2[,c("dist1", "dist2", "dist3", "dist4", "dist5")]) # detection data 

breaks <- c(0,1,2,3,4,5) # this needs to be length = J + 1 (J= no. of distance classes)

###### Stuff skylar is adding in to try and figure this out but is not part of code
length(butts2$practice)
length(butts2$treated)
#length(flowerdens$NoFlowers)
#length(flowerdens$survey_id)

unique(butts2$observer)

#######

# site covariates
sitecovs1 <- data.frame(
  ######################## site covariates
  "practice" = as.factor(butts2$practice),
  "treated" = as.factor(butts2$treated),
  "flowers" = as.numeric(butts2$flowers),
  
  # veg
  "canopy" = as.numeric(butts2$perc_canopy),
  "tallsap" = as.numeric(butts2$perc_tallsap),
  "shortsap" = as.numeric(butts2$perc_shortsap),
  "tallshrub" = as.numeric(butts2$perc_tallshrub),
  "shortshrub" = as.numeric(butts2$perc_shortshrub),      
  "forb" = as.numeric(butts2$perc_forb),
  "tallgrass" = as.numeric(butts2$perc_tallgrass),
  "shortgrass" = as.numeric(butts2$perc_shortgrass),
  "CWD" = as.numeric(butts2$perc_CWD),
  "litter" = as.numeric(butts2$perc_litter),
  "bare" = as.numeric(butts2$perc_bare),
  "sap" = as.numeric(butts2$perc_anysap),
  "shrub" = as.numeric(butts2$perc_anyshrub),
  "woody" = as.numeric(butts2$perc_anywoody),
  "grass" = as.numeric(butts2$perc_anygrass),
  
  ######################## survey covariates
  "visit" = as.numeric(butts2$visit),
  "temp" = butts2$temp,
  "observer" = as.factor(butts2$observer),
  "wind" = butts2$wind,
  "cloud" = butts2$cloud,
  "ordinal" = butts2$ordinal,
  "mssr" = butts2$mssr)
#sitecovs1[,"area"]<- ((800*1000)/10000)#adds area in ha surveyed

# creating unmarked frame

umf1 <- unmarkedFrameDS(y = butt.obs, 
                        survey = "line",
                        tlength = rep(50, nrow(butt.obs)),
                        unitsIn = "m",
                        dist.breaks = breaks, 
                        siteCovs = sitecovs1)
summary(umf1)
summary(siteCovs(umf1)) 

######Make sure everything above is correct !!!

mod0.exp <- distsamp(~1 ~1, data = umf1, keyfun = 'exp')
mod0.haz <- distsamp(~1 ~1, data = umf1, keyfun = 'hazard')
mod0.uni <- distsamp(~1 ~1, data = umf1, keyfun = 'uniform')
mod0.hn <- distsamp(~1 ~1, data = umf1, keyfun = 'halfnorm')

modlist1 <- list(mod0.exp = mod0.exp, mod0.haz = mod0.haz, mod0.hn = mod0.hn,
                 mod0.uni = mod0.uni)
aictab(modlist1, c.hat= 1.922013)

## +++++++++++++++++++++++++++++++
#         model ranking
## +++++++++++++++++++++++++++++++

p_null <- distsamp(~1 ~1, data = umf1, keyfun = 'hazard')
p_mssr <- distsamp(~scale(mssr) ~1, data = umf1, keyfun = 'hazard')
p_ord <- distsamp(~scale(ordinal) ~1, data = umf1, keyfun = 'hazard')
p_vis <- distsamp(~scale(visit) ~1, data = umf1, keyfun = 'hazard')
p_temp <- distsamp(~scale(temp) ~1, data = umf1, keyfun = 'hazard')
p_wind <- distsamp(~scale(wind) ~1, data = umf1, keyfun = 'hazard')
p_cloud <- distsamp(~scale(cloud) ~1, data = umf1, keyfun = 'hazard')

# this is how you provide starting values... may need to come back to this
#p_cloud2 <- distsamp(~cloud ~1, data = umf1, keyfun = 'hazard', starts=(coef(p_cloud)))

detmodlist <- list(p_null = p_null,
                   p_mssr = p_mssr,
                   p_ord = p_ord, 
                   p_temp = p_temp, 
                   p_cloud = p_cloud, 
                   p_wind = p_wind, 
                   p_vis = p_vis)
aictab(detmodlist, c.hat= 1.922013)

###############################################################################
# Building models
###############################################################################

lam_null <- distsamp(~scale(temp) ~1, data = umf1, keyfun = 'hazard')
lam_treat <- distsamp(~scale(temp) ~treated, data = umf1, keyfun = 'hazard')
lam_pract <- distsamp(~scale(temp) ~practice, data = umf1, keyfun = 'hazard')
lam_pract_treat <- distsamp(~scale(temp) ~practice + treated, data = umf1, keyfun = 'hazard')
lam_pract_x_treat <- distsamp(~scale(temp) ~practice * treated, data = umf1, keyfun = 'hazard')

lammodlist <- list(lam_null = lam_null, 
                   lam_pract = lam_pract, 
                   lam_treat = lam_treat, 
                   lam_pract_treat = lam_pract_treat, 
                   lam_pract_x_treat = lam_pract_x_treat)

aictab(lammodlist, c.hat= 1.922013)

###############################################################################

ModelToPredict <- lam_pract_x_treat
practlist <- c(unique(butts2$practice)[2], unique(butts2$practice)[2],
               unique(butts2$practice)[1],unique(butts2$practice)[1],
               unique(butts2$practice)[4], unique(butts2$practice)[4],
               unique(butts2$practice)[3], unique(butts2$practice)[3])
newdat1 = data.frame("practice" = practlist,
                     "treated" = c("pre", "post"))

pred1 <- predict(ModelToPredict, type = "state", newdata = newdat1, append = T)

#
treatment_colors <- rep(c("tan", "tomato", "lightyellow", "lightpink"), each = 2)

bp <- barplot(pred1$Predicted,
              col = treatment_colors,
              names.arg = c("pre", "post", "pre", "post", "pre", "post", "pre", "post"),
              ylim = c(0, max(pred1$upper) + 20), # Adjusting y-axis to include error bars
              ylab = "Butterfly Density (95% CI)")

arrows(x0 = bp, y0 = pred1$lower, # Lower bounds
       x1 = bp, y1 = pred1$upper, # Upper bounds
       angle = 90, code = 3, length = 0.1)
abline(h=0)

# Add custom treatment labels beneath the x-axis
treatment_labels <- c( "Brush mgmt.","Presc. fire", 
                      "Presc. graz.", "Wild. Hab. Pl.")

# Place treatment labels centered under each treatment group
midpoints <- tapply(bp, rep(1:4, each = 2), mean)  # Get the midpoint for each pair
text(x = midpoints, y = -105, labels = treatment_labels, xpd = TRUE)  # Adjust y for spacing

################################################################################
#adding flowers in
ModelToPredict <- lam_pract_x_treat_flow
practlist <- c(unique(butts2$practice)[2], unique(butts2$practice)[2],
               unique(butts2$practice)[1],unique(butts2$practice)[1],
               unique(butts2$practice)[4], unique(butts2$practice)[4],
               unique(butts2$practice)[3], unique(butts2$practice)[3])
newdat1 = data.frame("practice" = practlist,
                     "flowers" = 0,
                     "treated" = c("pre", "post"))

pred1 <- predict(ModelToPredict, type = "state", newdata = newdat1, append = T)
pred1
mean(pred1$Predicted)

#
treatment_colors <- rep(c("tan", "tomato", "lightyellow", "lightpink"), each = 2)

bp <- barplot(pred1$Predicted,
              col = treatment_colors,
              names.arg = c("pre", "post", "pre", "post", "pre", "post", "pre", "post"),
              ylim = c(0, max(pred1$upper) + 20), # Adjusting y-axis to include error bars
              ylab = "Butterfly Density (95% CI)")

arrows(x0 = bp, y0 = pred1$lower, # Lower bounds
       x1 = bp, y1 = pred1$upper, # Upper bounds
       angle = 90, code = 3, length = 0.1)
abline(h=0)

# Add custom treatment labels beneath the x-axis
treatment_labels <- c( "Brush mgmt.","Presc. fire", 
                       "Presc. graz.", "Wild. Hab. Pl.")

# Place treatment labels centered under each treatment group
midpoints <- tapply(bp, rep(1:4, each = 2), mean)  # Get the midpoint for each pair
text(x = midpoints, y = -15, labels = treatment_labels, xpd = TRUE)  # Adjust y for spacing
###############################################################################

lam_pract_x_treat <- distsamp(~scale(temp) ~practice * treated, data = umf1, keyfun = 'hazard')
lam_pract_x_treat_flow <- distsamp(~scale(temp) ~scale(log(flowers + 1)) + practice * treated, data = umf1, keyfun = 'hazard')

# does adding flowers help?
lammodlist2 <- list(lam_pract_x_treat = lam_pract_x_treat, 
                    lam_pract_x_treat_flow = lam_pract_x_treat_flow)

aictab(lammodlist2, c.hat= 1.922013)
####
##NEW SHG
lam_flowers <- distsamp(~scale(temp)~scale(log(flowers + 1)), data = umf1, keyfun="hazard")
lam_pract_flow <- distsamp(~scale(temp) ~practice + scale(log(flowers + 1)), data = umf1, keyfun = 'hazard')
lam_treat_flow <- distsamp(~scale(temp) ~treated + scale(log(flowers + 1)), data = umf1, keyfun ="hazard")
lam_pract_treat_flow <- distsamp(~scale(temp) ~practice + treated + scale(log(flowers + 1)), data = umf1, keyfun ="hazard")

lammodlist3 <- list(lam_null = lam_null, 
                    lam_pract = lam_pract, 
                    lam_treat = lam_treat,
                    lam_flowers = lam_flowers,
                    lam_treat_flow = lam_treat_flow,
                    lam_pract_flow = lam_pract_flow,
                    lam_pract_treat = lam_pract_treat, 
                    lam_pract_treat_flow = lam_pract_treat_flow,
                    lam_pract_x_treat = lam_pract_x_treat, 
                    lam_pract_x_treat_flow = lam_pract_x_treat_flow)
aictab(lammodlist3, c.hat= 1.922013)



##############################
#Detection Probability Figure as a function of distance
?detFuns # tells us that for gxhaz, we need (x, shape, scale) arguments. x = distances

###Modeling butterfly response to flower density figure
ModelToPredict <- p_temp
newdat1 = data.frame("practice" = "prescribed_burning",
                     "treated" = "post",
                     "temp" = seq(from=min((umf1@siteCovs$temp)),to=max((umf1@siteCovs$temp)),length.out=100))
pred1 <- predict(ModelToPredict, type = "det", newdata = newdat1, append = T)

plot(x=newdat1$temp,y=pred1$Predicted, type = "l", 
     ylim=c(min(pred1$lower), max(pred1$upper)))
lines(x=newdat1$temp, y=pred1$lower, type="l", lty = 2)
lines(x=newdat1$temp, y=pred1$upper, type="l", lty = 2)




#####
backTransform(mod0.haz, type= "det")#estimate = 1.19 =shape
exp(coef(mod0.haz, type = "scale")) #p(scale) = 1.40 = scale
gxhaz(0:15, shape = 1.19, scale = 1.40)
#now, create the plot
plot(0:15, gxhaz(0:15, shape =1.19, scale = 1.40),
     frame =F, type ="l", ylim=c(0,1),xlim=c(0,15),
     xlab="Distance (m)", ylab="Butterfly Detection Probability", lwd=3)




###############################################################################
# GOF
###############################################################################

fitstats <- function(fm) {
  observed <- getY(fm@data)
  expected <- fitted(fm)
  resids <- residuals(fm)
  sse <- sum(resids^2)
  chisq <- sum((observed - expected)^2 / expected)
  freeTuke <- sum((sqrt(observed) - sqrt(expected))^2)
  out <- c(SSE=sse, Chisq=chisq, freemanTukey=freeTuke)
  return(out)
}

##Getting errors here###
(pb <- parboot(lam_pract_x_treat, fitstats, nsim=25, report=1))
(c.hat <- pb@t0[2]/mean(pb@t.star[,2])) # 1.920553

###Modeling butterfly response to flower density figure
ModelToPredict <- lam_pract_x_treat_flow
newdat1 = data.frame("practice" = "prescribed_burning",
                     "treated" = "post",
                     "flowers" = seq(from=min((umf1@siteCovs$flowers)),to=max((umf1@siteCovs$flowers)),length.out=100))
pred1 <- predict(ModelToPredict, type = "state", newdata = newdat1, append = T)

plot(x=newdat1$flowers,y=pred1$Predicted, type = "l", 
     ylim=c(min(pred1$lower), max(pred1$upper)))
lines(x=newdat1$flowers, y=pred1$lower, type="l", lty = 2)
lines(x=newdat1$flowers, y=pred1$upper, type="l", lty = 2)

###############################################################################
#
#
#
#   SCRAP CODE BELOW THIS POINT
#
#
#
###############################################################################

ModelToPredict <- lam_pract_flowers
newdat1 = data.frame("practice" = unique(butts2$practice),
                     "flowers" = 0)
pred1 <- predict(ModelToPredict, type = "state", newdata = newdat1, append = T)

bp <- barplot(pred1$Predicted,
              names.arg = c("fire", "shrub", "planting", "grazing"),
              ylim = c(0, max(pred1$upper) + 20), # Adjusting y-axis to include error bars
              ylab = "Bee Density (95% CI)")

arrows(x0 = bp, y0 = pred1$lower, # Lower bounds
       x1 = bp, y1 = pred1$upper, # Upper bounds
       angle = 90, code = 3, length = 0.1)
abline(h=0)


##
min(umf1@siteCovs$flowers) # 0
max(umf1@siteCovs$flowers) # 356669

newdat1 = data.frame("practice" = "prescribed_burning",
                     "flowers" = seq(from = 0, to = 356669, length.out = 100))

pred1 <- predict(ModelToPredict, type = "state", newdata = newdat1, append = T)

plot(-1, -1, xlim = c(min(newdat1$flowers), max(newdat1$flowers)), 
     ylim = c(min(pred1$lower), max(pred1$upper)),
     ylab = "Bee Density (ind/ha)", xlab = "Flower Density (#/plot)")
lines(pred1$flowers, pred1$Predicted)
lines(pred1$flowers, pred1$lower, lty = 2)
lines(pred1$flowers, pred1$upper, lty = 2)

########### with pre/post

ModelToPredict <- lam_flowers_pract
practlist <- c(unique(bees1$practice)[1], unique(bees1$practice)[1],
               unique(bees1$practice)[2],unique(bees1$practice)[2],
               unique(bees1$practice)[3], unique(bees1$practice)[3],
               unique(bees1$practice)[4], unique(bees1$practice)[4])
newdat1 = data.frame("practice" = practlist,
                     "flowers" = 0)
pred1 <- predict(ModelToPredict, type = "lambda", newdata = newdat1, append = T)

bp <- barplot(pred1$Predicted,
              names.arg = c("pre", "post", "pre", "post", "pre", "post", "pre", "post"),
              ylim = c(0, max(pred1$upper) + 20), # Adjusting y-axis to include error bars
              ylab = "Bee Density (95% CI)")

arrows(x0 = bp, y0 = pred1$lower, # Lower bounds
       x1 = bp, y1 = pred1$upper, # Upper bounds
       angle = 90, code = 3, length = 0.1)
abline(h=0)

#### Detection Probability as a fxn of top ranked covariate (temp) ==> based on AIC
#backTransform(p_temp, type= "det")
p_temp@estimates[1]#estimate = 5.34 = shape
exp(coef(p_temp, type = "scale"))#p(scale)=1.21 =scale
gxhaz(0:15, shape = 5.34, scale = 1.21)

plot(0:15, gxhaz(0:15, shape =5.34, scale = 1.21),
     frame =F, type ="l", ylim=c(0,1),xlim=c(0,15),
     xlab="Temperature (F)", ylab="Butterfly Detection Probability", lwd=3)
###
unique(data1$temp_f)
