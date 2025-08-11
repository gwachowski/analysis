library(ggplot2)
library(tidyverse)
library(dplyr)
library(mlbench)
library(MASS)
library(pROC)

df.pff<-read.csv('Sample_PFF_Data.csv')
glimpse(df.pff) #Obbserve data types for each column

play_ids<-df.pff%>%dplyr::select(PLAYID, RUNPASS)%>%rename(PREVIOUSRUNPASS = RUNPASS) #Create mapping for RUNPASS and PLAYID
df.pff<-merge(df.pff, play_ids, by.x = 'PREVIOUSPFFPLAYID', by.y='PLAYID') #merge with original to have a column for what the previous play was by playid

unique(df.pff$DEFPERSONNEL) #Observe all of the possibilities in order to mutate

df.pff<-df.pff%>%
  filter(#Remove garbage time
         GARBAGETIME == 0, 
         #Remove if play wasn't a drive
         !is.na(DRIVE), 
         #Remove inconsistent defensive and offensive personnel packages
         DEFPERSONNEL != "10 Men" & DEFPERSONNEL!= "12 Men" & 
         DEFPERSONNEL!= "X-X-X" &  DEFPERSONNEL!="",
         OFFPERSONNELBASIC != 'Unknown' & OFFPERSONNELBASIC != "10 Men" & 
         OFFPERSONNELBASIC != "12 Men"
         )%>%
  mutate(across(DEFPERSONNEL, str_replace, '-', '/'))%>% #Fix inconsistent defensive personnel markers
  mutate(across(DEFPERSONNEL, str_replace, '-', '/'))%>%
  separate_wider_delim(CLOCK, ":", names = c("MINUTES", "SECONDS"))%>% #Separate Clock to get minutes and seconds
  separate_wider_delim(OFFPERSONNELBASIC, "(", names = c("RBTE", "EXTRA"),   too_few = c( "align_start"))%>% #Separate Off personnel to tally positions
  separate_wider_delim(DEFPERSONNEL, '/', names = c('NUMDEFLINE', 'NUMLINEBACK', 'NUMDEFBACK'))%>% #Separate DEFPERSONNEL to number of defensive linemen, linebackers, and defensive backs
  mutate_at(c('NUMDEFLINE', 'NUMLINEBACK', 'NUMDEFBACK'), as.numeric)%>% #Make columns numeric instead of character
  mutate(RUNPASS = ifelse(RUNPASS == 'P', 1, 0), #Create a binary for RUNPASS
         PREVIOUSRUNPASS = ifelse(PREVIOUSRUNPASS == 'P', 1, 0),
         PENALTYYARDS = ifelse(is.na(PENALTYYARDS), 0, PENALTYYARDS), #Change NAs or blanks to 0
         RBSINBACKFIELD = ifelse(is.na(RBSINBACKFIELD), 0, RBSINBACKFIELD),
         FGRANGE = ifelse(FIELDPOSITION <= 35, 1, 0),#Create field goal range
         SECONDS = as.numeric(SECONDS) / 60, #Divide the seconds from Clock to get a time decimal
         MINUTES = as.numeric(MINUTES),
         TIMELEFT = MINUTES + SECONDS, #Create how much time is left in quarter by the separated clock data
         HASH = ifelse(HASH == 'R', 1, #Turning all categorizations to numeric
                       ifelse(HASH == 'C', 2, 
                              ifelse(HASH == 'L', 3, 0))),
         RBDIRECTION = ifelse(RBDIRECTION == 'R', 1,
                              ifelse(RBDIRECTION == 'L', 2, 0)),
         SHOTGUN = ifelse(SHOTGUN=='S', 1, 0),
         MOFOCSHOWN = ifelse(MOFOCSHOWN == 'O', 1, 0),
         PISTOL = ifelse(PISTOL == 'P', 1, 0),
         TWOMIN = ifelse(MINUTES <2 , 1, 0),
         EXTRA = ifelse(is.na(EXTRA), 0, EXTRA),
         EXTRAOL = ifelse(EXTRA %in% c("*)", "**)" ,"*+Q)"), 1, 0),
         NUMQBS = ifelse(EXTRA %in% c("+Q)","*+Q)"), 2, 
                         ifelse(EXTRA == "-Q)" ,0, 1)),
         NUMTE = ifelse(as.numeric(RBTE) %in% c(1, 11, 21, 31), 1, 
                        ifelse(as.numeric(RBTE) %in% c(2, 12, 22), 2, 
                               ifelse(as.numeric(RBTE) %in% c(3, 13, 23), 3, 
                                      ifelse(as.numeric(RBTE) == 14, 4, 0)))))%>%
  mutate(across(where(~all(unique(.[!is.na(.)]) %in% c("0","1"))), as.factor))%>%
  dplyr::select( TWOMIN,  NUMDEFLINE, NUMLINEBACK,  NUMDEFBACK, 
                 DEFSUBSTITUTIONS,  DEFTIMEOUTSREMAINING, DISTANCE, DOWN,
                 DRIVE, EXTRAOL, FIELDPOSITION,   HASH,                   
                 MOFOCSHOWN, NOHUDDLE,  NUMTE,  NUMQBS,           
                 OFFFORMATIONUNBALANCED,OFFSUBSTITUTIONS,       
                 OFFTIMEOUTSREMAINING, OPTION,  PISTOL,                 
                 PLAYACTION, QUARTER, RBSINBACKFIELD, RUNPASS,                
                 RUNPASSOPTION, SCOREDIFFERENTIAL,SCREEN,                 
                 SHIFTMOTION,   SHOTGUN,                
                 SPOTLEFT,  STUNT, TRICKLOOK,              
                 PREVIOUSRUNPASS,  FGRANGE,                
                 TIMELEFT   )
#Remove defensive line shift and temp as they were all zero
#Removed columns that came after the play instead of influencing run vs. pass, including DRIVEENDEVENT,	DRIVEENDFIELDPOSITION,	DRIVEENDPLAYNUMBER,	DRIVESTARTEVENT,	DRIVESTARTFIELDPOSITION, etc.

#create bins for distance to do on down
df.pff$DISTANCE_BIN <- as.factor(ifelse(df.pff$DISTANCE<=2,"0–2",ifelse(df.pff$DISTANCE<=7 & df.pff$DISTANCE>=3,"3-7", ifelse(df.pff$DISTANCE>=8 & df.pff$DISTANCE <=10, "8-10", "11+"))))




head(df.pff) #get a look at newly mutated data

xtabs(~RUNPASS + PREVIOUSRUNPASS, data = df.pff) #Observe instances of run or pass based on previous play simply

boxplot(DOWN~RUNPASS, data = df.pff)

cdplot(RUNPASS ~ DISTANCE, data=df.pff)



#Everything happening to influence play call before even getting to the line
df.situation <- df.pff%>%
                  dplyr::select(TWOMIN,DEFSUBSTITUTIONS, DEFTIMEOUTSREMAINING,
                         DISTANCE_BIN, DOWN, DRIVE, FIELDPOSITION, HASH,
                         OFFSUBSTITUTIONS, OFFTIMEOUTSREMAINING, QUARTER,
                         SCOREDIFFERENTIAL, PREVIOUSRUNPASS, FGRANGE,
                         TIMELEFT, RUNPASS
                         )


## 75% of the sample size
smp_size <- floor(0.75 * nrow(df.situation))

## set the seed to make your partition reproducible
set.seed(123)
train_pff<- sample(seq_len(nrow(df.situation)), size = smp_size)

train <- df.situation[train_pff, ]
test <- df.situation[-train_pff, ]

library(rpart)
library(rpart.plot)
fit <- rpart(RUNPASS~., data = train, method = 'class')
rpart.plot(fit, extra = 106, main = "Decision Tree for the RUN vs. PASS")

predict_unseen <-predict(fit, test, type = 'class')
table_mat <- table(test$RUNPASS, predict_unseen)
table_mat

accuracy_Test <- sum(diag(table_mat)) / sum(table_mat)
accuracy_Test

accuracy_tune <- function(fit) {
  predict_unseen <- predict(fit, test, type = 'class')
  table_mat <- table(test$RUNPASS, predict_unseen)
  accuracy_Test <- sum(diag(table_mat)) / sum(table_mat)
  accuracy_Test
}

control <- rpart.control(minsplit = 5,
                         minbucket = round(5 / 3),
                         maxdepth = 6,
                         cp = 0)

tune_fit <- rpart(RUNPASS~., data = train, method = 'class', control = control)
rpart.plot(tune_fit, extra = 106)
predict_unseen <-predict(tune_fit, test, type = 'class')
table_mat <- table(test$RUNPASS, predict_unseen)
table_mat

accuracy_tune(tune_fit)

#Show the tree rules in text form
rules <- rpart.rules(tune_fit)
print(rules)

# Create a variable importance plot
var_importance <- vip::vip(tune_fit, num_features = 10)
print(var_importance)


