library(readxl)
GALS_Final_Dataset <- read_excel("GALS_Comments_Final_Dataset.xlsx")
View(GALS_Final_Dataset)

#Exclude excluded comments
ExcludedBoolean1=GALS_Final_Dataset$`Commented?`!="EXCL 1 - No comment"
ExcludedData1=GALS_Final_Dataset[ExcludedBoolean1,]
ExcludedBoolean2=ExcludedData1$`Commented?`!="EXCL 2 - Thanks only"
ExcludedData2=ExcludedData1[ExcludedBoolean2,]
ExcludedBoolean3=ExcludedData2$`Commented?`!="EXCL 3 - SPARK"
ExcludedData3=ExcludedData2[ExcludedBoolean3,]
ExcludedBoolean4=ExcludedData3$`Commented?`!="EXCL 4 - Not survey"
ExcludedData4=ExcludedData3[ExcludedBoolean4,]
ExcludedBoolean5=ExcludedData4$`Commented?`!="EXCL 5 - Meaning unclear"
ExcludedData5=ExcludedData4[ExcludedBoolean5,]

# Remove comments that specifically refer to Tawa race scale questions
ExcludedTawaBoolean=ExcludedData5$RACE_SCALE==0
ExcludedData6=ExcludedData5[ExcludedTawaBoolean,]

# Data = dataset of both commenters and noncommenters, with all exclusions removed:
Data=ExcludedData6

# Create Commenters and NonCommenters Datasets
CommentersBoolean=Data$`Commented Y/N`=="Y"
CommentersData=Data[CommentersBoolean,]
NonCommentersBoolean=Data$`Commented Y/N`=="N"
NonComData=Data[NonCommentersBoolean,]


#DEMOGRAPHICS
#Age 40 years or older (y/n) and commenter status (y/n)
chisq.test(table(Data$`Commented Y/N`,Data$Q25a_Age_Grouped))

#Gender: Male (y/n) and commenter status (y/n)
chisq.test(table(Data$`Commented Y/N`,Data$Q25a_Gender_Grouped))

#Hispanic or Latino Descent (y/n) and commenter status (y/n)
chisq.test(table(Data$`Commented Y/N`,Data$Q25_ethnicity))

#Asian descent (y/n) and commenter status (y/n)
chisq.test(table(Data$`Commented Y/N`,Data$sq25_asian))

#Other descent (y/n) and commenter status (y/n)
chisq.test(table(Data$`Commented Y/N`,Data$sq25_other))

#Native American Descent (y/n) and commenter status (y/n)
chisq.test(table(Data$`Commented Y/N`,Data$sq25_native_amer))

#Native Hawaiian Descent (y/n) and commenter status (y/n)
chisq.test(table(Data$`Commented Y/N`,Data$sq25_native_hawaiian))

#White (y/n) and commenter status (y/n)
chisq.test(table(Data$`Commented Y/N`,Data$sq25_white))

#African-American (y/n) and commenter status (y/n)
chisq.test(table(Data$`Commented Y/N`,Data$sq25_african_amer))

#Education: associates degree or higher (y/n) and commenter status (y/n)
chisq.test(table(Data$`Commented Y/N`,Data$Q25a_Education_Grouped))

#Religion: no religion (y/n) and commenter status (y/n)
chisq.test(table(Data$`Commented Y/N`,Data$Q25a_religion_grouped))


#EXPERIENCE WITH AUTISM

#Autistic (y/n) and commenter status (y/n)
chisq.test(table(Data$`Commented Y/N`,Data$Q11a_Self_Autistic))

#Someone else in life autistic (y/n) and commenter status (y/n)
chisq.test(table(Data$`Commented Y/N`,Data$Q13a_Life_Autistic))

#Immediate family member autistic (y/n) and commenter status (y/n)
chisq.test(table(Data$`Commented Y/N`,Data$Q12a_Fam_Autistic))

#Ten or more interactions (y/n) and commenter status (y/n)
chisq.test(table(Data$`Commented Y/N`,Data$Q14a_autism_interact_grouped))

#TV film or book with an autistic character (y/n) and commenter status (y/n)
chisq.test(table(Data$`Commented Y/N`,Data$Q14a_Autism_Character))

#Read about or discussed (y/n) and commenter status (y/n)
chisq.test(table(Data$`Commented Y/N`,Data$Q14a_Autism_read_grouped))


#GENETIC LITERACY

#Familiarity
wilcox.test(NonComData$`Q01_Familiarity (Average)`,CommentersData$`Q01_Familiarity (Average)`)

#Knowledge
wilcox.test(NonComData$Knowledge,CommentersData$Knowledge)

#Skills
wilcox.test(NonComData$Skills,CommentersData$Skills)

#Confidence in knowledge
wilcox.test(NonComData$`Q5_Confidence (Average)`, CommentersData$`Q5_Confidence (Average)`)

#Confidence in decision-making
wilcox.test(NonComData$`Q03_Scenarios (Average)`,CommentersData$`Q03_Scenarios (Average)`)


#GENETIC TESTING AND GENETIC CONDITIONS

#Genetic testing knowledge
wilcox.test(CommentersData$Q10_Gen_Test_Know,NonComData$Q10_Gen_Test_Know)

#Immediate family with genetic condition
chisq.test(table(Data$`Commented Y/N`,Data$Q08a_Family_Disease))

#Self or family had had some form of genetic testing
chisq.test(table(Data$`Commented Y/N`,Data$Q08a_Family_Testing))

#Value of learning more about genetics and health
wilcox.test(NonComData$Q2_Importance,CommentersData$Q2_Importance)

#Attitudes towards genetic testing
wilcox.test(CommentersData$Q9_Gen_Test_Attitudes,NonComData$Q9_Gen_Test_Attitudes)

#Attitudes towards autistic people's families getting genetic testing
wilcox.test(NonComData$Q15_AASDGT_Combined,CommentersData$Q15_AASDGT_Combined)


#SURVEY RATING

#How important is this research topic
wilcox.test(NonComData$Rate_Topic,CommentersData$Rate_Topic)

#Rate experience participating in this survey
wilcox.test(NonComData$Rate_Study,CommentersData$Rate_Study)


#THEMATIC FRAMEWORK

#Theme sets
OpinionBoolean=CommentersData$Opinion==1
OpinionData=CommentersData[OpinionBoolean,]
DesignBoolean=CommentersData$Opinion!=1
DesignData=CommentersData[NotOpinionBoolean,]

#Subtheme sets
#Design subthemes
UXBoolean=CommentersData$UX==1
UXData=CommentersData[UXBoolean,]
StructureBoolean=CommentersData$Structure==1
StructureData=CommentersData[StructureBoolean,]
ContentBoolean=CommentersData$Content==1
ContentData=CommentersData[ContentBoolean,]
RelevanceBoolean=CommentersData$Relevance==1
RelevanceData=CommentersData[RelevanceBoolean,]
#Opinion subthemes
InterestBoolean=CommentersData$Interest==1
InterestData=CommentersData[InterestBoolean,]
IdentityBoolean=CommentersData$Identity==1
IdentityData=CommentersData[IdentityBoolean,]
ConcernBoolean=CommentersData$Concern==1
ConcernData=CommentersData[ConcernBoolean,]

#Sub-theme x autism diagnosis (bar chart)
  # Create Autisic and Nonautistic commenters subsets
  AutisticBoolean=CommentersData$Q11a_Self_Autistic=="Yes"
  AutisticData=CommentersData[AutisticBoolean,]
  NonautisticBoolean=CommentersData$Q11a_Self_Autistic!="Yes"
  NonautisticData=CommentersData[NonautisticBoolean,]

  # Subthemes x autism diagnosis ####
  table(UXData$Q11a_Self_Autistic)
  table(StructureData$Q11a_Self_Autistic)
  table(ContentData$Q11a_Self_Autistic)
  table(RelevanceData$Q11a_Self_Autistic)
  table(InterestData$Q11a_Self_Autistic)
  table(IdentityData$Q11a_Self_Autistic)
  table(ConcernData$Q11a_Self_Autistic)
  
  SubThemeAutVector=c("Yes","No or Not Sure")
  UXvec=c(29,15)
  Structurevec=c(62,33)
  Contentvec=c(46,40)
  Relevancevec=c(6,19)
  Interestvec=c(47,67)
  Identityvec=c(22,19)
  Concernvec=c(22,19)
  
  DesignSubthemesSent=data.frame(Relevancevec,Contentvec,Structurevec,UXvec,
                                 Interestvec,Identityvec,Concernvec)
  print(DesignSubthemesSent)
  
  UX=UXvec/(sum(UXvec))
  Structure=UXvec/(sum(UXvec))
  Content=Contentvec/(sum(Contentvec))
  Relevance=Relevancevec/(sum(Relevancevec))
  Interest=Interestvec/(sum(Interestvec))
  Identity=Identityvec/(sum(Identityvec))
  Concern=Concernvec/(sum(Concernvec))
  
  SubthemesPercentages=data.frame(Relevance,Content,Structure,UX,
                                  Interest,Identity,Concern)
  print(SubthemesPercentages)
  
  barplot(as.matrix(SubthemesPercentages),main="Subtheme x Autism diagnosis",
          col=c("#2B6BFF","#9FECE5"), ylim=c(0,1), xlim=c(0,10.5))
  legend(8.75,0.4,legend=c("Yes","No or Not Sure"),pch=16,col=c("#2B6BFF","#9FECE5"),
         box.col="#FFFFFF")
  

#Comment sentiment
  PosComBoolean=CommentersData$Sentiment=="Positive"
  PosComData=CommentersData[PosComBoolean,]
  NeuComBoolean=CommentersData$Sentiment=="Neutral"
  NeuComData=CommentersData[NeuComBoolean,]
  MixComBoolean=CommentersData$Sentiment=="Mixed"
  MixComData=CommentersData[MixComBoolean,]
  #Frequenies
  Negative=c(156)
  Mixed=c(25)
  Positive=c(85)
  Neutral=c(46)
  #As percentages
  Sentiment=c(156/315,25/315,85/315,46/315)
  sentimenttable=data.frame(Sentiment)
  print(sentimenttable)
  
  barplot(as.matrix(sentimenttable),ylab="Percentage",ylim=c(0,1),xlim=c(0,4),
          main="Sentiment of comments",col=c("#D88878","#BD93EA","#B2f785","#34C0E3"))
  legend(1.5,0.6,legend=c("Neutral","Positive","Mixed","Negative"),pch=16,
         col=c("#34C0E3","#B2f785","#BD93EA","#D88878"),box.col="#FFFFFF")
  
#Sentiment x autism diagnosis (bar chart)

  # Autism diagnosis x sentiment ####
  table(CommentersData$Sentiment)
  table(AutisticData$Sentiment)
  table(NonautisticData$Sentiment)
  
  SentVector=c("Negative","Mixed","Positive","Neutral")
  AutisticVec=c(93,14,31,18)
  NonAutisticVec=c(63,11,54,31)
  
  AutismSentiment=data.frame(AutisticVec,NonAutisticVec)
  print(AutismSentiment)
  
  Autistic=AutisticVec/(sum(AutisticVec))
  NonAutistic=NonAutisticVec/(sum(NonAutisticVec))
  AutismSentimentPercentages=data.frame(Autistic,NonAutistic)
  print(AutismSentimentPercentages)
  
  barplot(as.matrix(AutismSentimentPercentages),main="Autistic vs non-autistic participants:
Comment sentiment",col=c("#D88878","#BD93EA","#B2f785","#34C0E3"), ylim=c(0,1), xlim=c(0,4.5),
          ylab="Percentage",
          names=c("Autistic Commenters","Non-autistic Commenters"))
  legend("right",legend=c("Neutral","Positive","Mixed","Negative"),
         pch=16,col=c("#34C0E3","#B2F785","#BD93EA","#D88878"),
         box.col="#FFFFFF")
  
  #Autistic % negative 0.59615385
  #Nonautistic % negative 0.39622642
  # Two-proportion z test
  # Autistic Commenters = 156
  # Nonautsitic Commenters = 159
  #"Cases" = Negative
  #Sample proportion for Autistic = 93/156
  #Sample proportion for Nonautistic = 63/159
  prop.test(x=c(93,63), n=c(156,159), alternative="two.sided")
  
  #Autistic % positive 0.19871795
  #Nonautistic % positive 0.33962264
  # Two-proportion z test
  # Autistic Commenters = 156
  # Nonautsitic Commenters = 159
  #"Cases" = Positive
  #Sample proportion for Autistic = 31/156
  #Sample proportion for Nonautistic = 54/159
  prop.test(x=c(31,54), n=c(156,159), alternative="two.sided")
  
#Sentiment x sub-theme

table(UXData$Sentiment)
table(StructureData$Sentiment)
table(ContentData$Sentiment)
table(RelevanceData$Sentiment)

table(InterestData$Sentiment)
table(IdentityData$Sentiment)
table(ConcernData$Sentiment)

SentVector=c("Negative","Mixed","Positive","Neutral")
UXvec=c(25,8,4,7)
Structurevec=c(79,13,0,3)
Contentvec=c(52,7,21,6)
Relevancevec=c(21,1,0,3)

Interestvec=c(15,16,57,26)
Identityvec=c(28,5,1,7)
Concernvec=c(28,5,1,7)

DesignSubthemesSent=data.frame(Relevancevec,Contentvec,Structurevec,UXvec,
                               Interestvec,Identityvec,Concernvec)
print(DesignSubthemesSent)

Relevance=Relevancevec/(sum(Relevancevec))
Content=Contentvec/(sum(Contentvec))
Structure=Structurevec/(sum(Structurevec))
UX=UXvec/(sum(UXvec))

Interest=Interestvec/(sum(Interestvec))
Identity=Identityvec/(sum(Identityvec))
Concern=Concernvec/(sum(Concernvec))

SubthemesPercentages=data.frame(Relevance,Content,Structure,UX,Interest,
                                Identity,Concern)
print(SubthemesPercentages)

barplot(as.matrix(SubthemesPercentages),main="Subthemes:
Comment sentiment",col=c("#D88878","#BD93EA","#B2f785","#34C0E3"),
        ylim=c(0,1), xlim=c(0,10),ylab="Percentage")
legend("right",legend=c("Other","Positive","Mixed","Negative"),
       pch=16,col=c("#34C0E3","#B2F785","#BD93EA","#D88878"),box.col="#FFFFFF")
