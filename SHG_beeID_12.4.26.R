library(readxl)
data1 <- readxl::read_xlsx("./2024-26_CEAP_MASTER_11.5.2026.xlsx", sheet = "beeID2024")
data1 <- as.data.frame(data1)

data1$treatment_status[data1$treatment_status == "Pre"]<- "pre"
data1$treatment_status[data1$treatment_status == "Post"]<- "post"
unique(data1$treatment_status)
data1<- subset(data1, treatment_status == "pre"| treatment_status== "post")

# weed out some "garbage" points
unique(data1$conservation_practice)
data1 <- subset(data1, conservation_practice == "prescribed_burning"|
                  conservation_practice =="brush_management"|
                  conservation_practice == "wildlife_hab_planting"|
                  conservation_practice == "prescribed_grazing")


# eliminate survey days where traps were not deployed
unique(data1$Prelim_ID)
data1 <- subset(data1, Prelim_ID == "bee"| Prelim_ID == "none")

# add "trt" column
data1$trt <- paste0(data1$conservation_practice, "_", data1$treatment_status)
unique(data1$trt)
unique(data1$`Specimen ID`)
data1 <- subset(data1, `Specimen ID` !="Lasioglossum sp." |`Specimen ID` != "Ceratina sp."|
                  `Specimen ID` != "Perdita sp."| `Specimen ID` != "Melissodes sp.")

##### 

NumSurveys <- length(unique(data1$survey))

# make blank data.frame to hold results of for() loop
BigBeeDF <- data.frame("occasion" = character(), "trt" = character(), 
                       "numbBees" = numeric(), "numbSpp" = numeric())

for(i in 1:NumSurveys){
  
  # i = 50
  occasion_i <- unique(data1$survey)[i] # occasion
  
  # subset the data
  data_i <- subset(data1, survey == occasion_i)
  
  # obtain treatment
  treatment_i <- data_i$trt[1]
  
  # count the number of bees
  numb_bees_i <- nrow(subset(data_i, Prelim_ID == "bee")) # number of bees
  
  # count the number of bee genera in the sample
  data_i_bees <- subset(data_i, Prelim_ID == "bee")
  numb_spp_i <- length(unique(data_i_bees$`Specimen ID`)) # number of unique species
  
  NewRow <- data.frame("occasion" = occasion_i, "trt" = treatment_i, 
                       "numbBees" = numb_bees_i, "numbSpp" = numb_spp_i)
  BigBeeDF <- rbind(BigBeeDF, NewRow)
  print(paste0("Run number ", i, " of ", NumSurveys, " is complete"))
  Sys.sleep(0.01)
  
}
# Toy boxplot example
df <- data.frame(Trt = sample(c("Pre", "Post"), 20, replace = T),
                 Response = rnorm(20))
df$Trt <- factor(df$Trt, levels = c("Pre", "Post"))


boxplot(Response ~ Trt, data = df)



BiggerBeeDF <- data.frame("trt" = character(), 
                          "meanRichness" = numeric(), "LCIRichness" = numeric(), "UCIRichness" = numeric(),
                          "meanNumbBees" = numeric(), "LCINumbBees" = numeric(), "UCINumbBees" = numeric())

for(a in 1:8){ # 1-8 because there are eight treatments
  
  # a = 1
  trt_a <- unique(BigBeeDF$trt)[a] # occasion
  
  # subset BigDF just to keep trt "a"
  BigBeeDF_a <- subset(BigBeeDF, trt == trt_a)
  
  # calculate mean richness
  mean_rich_a <- mean(BigBeeDF_a$numbSpp)
  
  # calculate richness confidence interval
  CI_rich_a <- 1.96*sd(BigBeeDF_a$numbSpp)/sqrt(nrow(BigBeeDF_a))
  LCI_rich_a <- mean_rich_a - CI_rich_a
  UCI_rich_a <- mean_rich_a + CI_rich_a
  
  # calculate mean number of bees
  mean_numbBees_a <- mean(BigBeeDF_a$numbBees)
  
  # calculate richness confidence interval
  CI_numbBees_a <- 1.96*sd(BigBeeDF_a$numbBees)/sqrt(nrow(BigBeeDF_a))
  LCI_numbBees_a <- mean_numbBees_a - CI_numbBees_a
  UCI_numbBees_a <- mean_numbBees_a + CI_numbBees_a
  
  # assemble parts
  NewRow <- data.frame("trt" = trt_a, 
                       "meanRichness" = mean_rich_a, "LCIRichness" = LCI_rich_a, "UCIRichness" = UCI_rich_a,
                       "meanNumbBees" = mean_numbBees_a, "LCINumbBees" = LCI_numbBees_a, "UCINumbBees" = UCI_numbBees_a)
  BiggerBeeDF <- rbind(BiggerBeeDF, NewRow)
}

BiggerBeeDF <- BiggerBeeDF[order(BiggerBeeDF$trt), ]
###
# cumulative number of genera per treatment
BeeSpeciesDF <- data.frame("trt" = character(), "cumRich" = numeric())

for(z in 1:8){
  # z = 1
  data3 <- subset(data1, `Specimen ID` != "none")
  data3 <- subset(data3, Prelim_ID == "bee")
  trt_z <- unique(data3$trt)[z] # treatment
  data3_z <- subset(data3, trt == trt_z)
  NumbBeeSpp_z <- length(unique(data3_z$`Specimen ID`))
  NewrowBeeSpp <- data.frame("trt" = trt_z, "cumRich" = NumbBeeSpp_z)
  BeeSpeciesDF <- rbind(BeeSpeciesDF, NewrowBeeSpp)
  
}
BeeSpeciesDF <- BeeSpeciesDF[order(BeeSpeciesDF$trt), ]
BeeSpeciesDF
#ButtSpeciesDF

#BiggerButtDF
BiggerBeeDF
treatment_colors <- rep(c("tan", "tomato", "lightyellow", "lightpink"), each = 2)

bp <- barplot(BiggerBeeDF$meanRichness,
              col = treatment_colors,
              names.arg = c("pre", "post", "pre", "post", "pre", "post", "pre", "post"),
              ylim = c(0, max(BiggerBeeDF$UCIRichness) + 3), # Adjusting y-axis to include error bars
              ylab = "Bee Species Richness (95% CI)")

arrows(x0 = bp, y0 = BiggerBeeDF$LCIRichness, # Lower bounds
       x1 = bp, y1 = BiggerBeeDF$UCIRichness, # Upper bounds
       angle = 90, code = 3, length = 0.1)
abline(h=0)

# Add custom treatment labels beneath the x-axis
treatment_labels <- c( "Brush mgmt.","Presc. fire", 
                       "Presc. graz.", "Wild. Hab. Pl.")

# Place treatment labels centered under each treatment group
midpoints <- tapply(bp, rep(1:4, each = 2), mean)  # Get the midpoint for each pair
text(x = midpoints, y = -1.25, labels = treatment_labels, xpd = TRUE)  # Adjust y for spacing



########
#non-parametric anova on bee species diversity
#Kruskal-Wallace
BeeID.KW <- subset(BigBeeDF, trt == "prescribed_burning_pre" | trt == "prescribed_burning_post" |trt == "brush_management_pre"|
                       trt == "brush_management_post"|trt =="wildlife_hab_planting_pre"| trt =="wildlife_hab_planting_post"|
                       trt == "prescribed_grazing_pre"| trt == "prescribed_grazing_post") #only using cleaned treatment + practice data

unique(BeeID.KW$trt)#double checking treatment
log_my_data <- as.data.frame(BeeID.KW)#creating data frame for Kruskal-Wallis test

kruskal.test(BeeID.KW$numbSpp ~ BeeID.KW$trt, data = log_my_data)

#install.packages("rstatix")
library(rstatix)

log_my_data %>% dunn_test(numbSpp ~ trt)
library(FSA)
library(rcompanion)

# Perform the Dunn Test with NO p-value adjustment ("none")
dunn_results <- dunnTest(numbSpp ~ trt, 
                         data = log_my_data, 
                         method = "none") # "none" specifies the unadjusted method

#Extract the comparison dataframe
logcomparison_df <- dunn_results$res

#Generate the compact letter display (CLD)
logletter_groupings <- cldList(P.unadj ~ Comparison, 
                               data = logcomparison_df, 
                               threshold = 0.05) # Uses your preferred alpha level

#View the final letter groupings for log(flowers)
print(logletter_groupings)





##################
#Butterflies???
# make blank data.frame to hold results of for() loop
BigButtDF <- data.frame("occasion" = character(), "trt" = character(), 
                        "numbButts" = numeric(), "numbSpp" = numeric())

for(i in 1:NumSurveys){
  
  #i = 50
  occasion_i <- unique(data1$survey)[i] # occasion
  
  # subset the data
  data_i <- subset(data1, survey == occasion_i)
  
  # obtain treatment
  treatment_i <- data_i$trt[1]
  
  # count the number of bees
  numb_butts_i <- nrow(subset(data_i, Prelim_ID == "butterfly")) # number of butterflies
  
  # count the number of bee genera in the sample
  data_i_butts <- subset(data_i, Prelim_ID == "butterfly")
  numb_spp_i <- length(unique(data_i_butts$`Specimen ID`)) # number of unique genera
  
  NewRow <- data.frame("occasion" = occasion_i, "trt" = treatment_i, 
                       "numbButts" = numb_butts_i, "numbSpp" = numb_spp_i)
  BigButtDF <- rbind(BigButtDF, NewRow)
  print(paste0("Run number ", i, " of ", NumSurveys, " is complete"))
  Sys.sleep(0.01)
  
}
BiggerButtDF <- data.frame("trt" = character(), 
                           "meanRichness" = numeric(), "LCIRichness" = numeric(), "UCIRichness" = numeric(),
                           "meanNumbButts" = numeric(), "LCINumbButts" = numeric(), "UCINumbButts" = numeric())

for(a in 1:8){ # 1-8 because there are eight treatments
  
  # a = 1
  trt_a <- unique(BigButtDF$trt)[a] # occasion
  
  # subset BigDF just to keep trt "a"
  BigButtDF_a <- subset(BigButtDF, trt == trt_a)
  
  # calculate mean richness
  mean_rich_a <- mean(BigButtDF_a$numbSpp)
  
  # calculate richness confidence interval
  CI_rich_a <- 1.96*sd(BigButtDF_a$numbSpp)/sqrt(nrow(BigButtDF_a))
  LCI_rich_a <- mean_rich_a - CI_rich_a
  UCI_rich_a <- mean_rich_a + CI_rich_a
  
  # calculate mean number of bees
  mean_numbButts_a <- mean(BigButtDF_a$numbButts)
  
  # calculate richness confidence interval
  CI_numbButts_a <- 1.96*sd(BigButtDF_a$numbButts)/sqrt(nrow(BigButtDF_a))
  LCI_numbButts_a <- mean_numbButts_a - CI_numbButts_a
  UCI_numbButts_a <- mean_numbButts_a + CI_numbButts_a
  
  # assemble parts
  NewRow <- data.frame("trt" = trt_a, 
                       "meanRichness" = mean_rich_a, "LCIRichness" = LCI_rich_a, "UCIRichness" = UCI_rich_a,
                       "meanNumbButts" = mean_numbButts_a, "LCINumbButts" = LCI_numbButts_a, "UCINumbButts" = UCI_numbButts_a)
  BiggerButtDF <- rbind(BiggerButtDF, NewRow)
}

BiggerButtDF <- BiggerButtDF[order(BiggerButtDF$trt), ]

# cumulative number of genera per treatment

ButtSpeciesDF <- data.frame("trt" = character(), "cumRich" = numeric())
for(z in 1:8){
  # z = 1
  data2 <- subset(data1, 'Specimen ID' != "none")
  data2 <- subset(data1, Prelim_ID == "butterfly")
  trt_z <- unique(data2$trt)[z] # treatment
  data2_z <- subset(data2, trt == trt_z)
  NumbButtSpp_z <- length(unique(data2_z$`Specimen ID`))
  NewrowButtSpp <- data.frame("trt" = trt_z, "cumRich" = NumbButtSpp_z)
  ButtSpeciesDF <- rbind(ButtSpeciesDF, NewrowButtSpp)
  
}
ButtSpeciesDF <- ButtSpeciesDF[order(ButtSpeciesDF$trt), ]
ButtSpeciesDF
###
##Resulting data frames
BiggerButtDF # has confidence intervals and mean for richness and number of butterflies
ButtGenusDF # just genus richness (butterflies)


BiggerBeeDF # has confidence intervals and mean for richness and number of bees
BeeGenusDF # just genus richness (bees)
############



