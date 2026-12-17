# This script is for all of the annual QA that needs doing of the Witset MR data

library(tidyverse) #; citation("tidyverse")
library(readxl) #; citation("readxl")
library(lubridate) #; citation("lubridate")
library(recapr)
library(gridExtra)

# load exported tables for Dates, SK, CO, CH, ST, and (new in 2023) the seine effort
# note that these are the unaltered tables exported as-is from 
# Witset_Fish_Tagging_Data_V3_MASTER.accdb and later years

# Each species table has the same headings so I just rbind them here and 
# connect with the dates table with a left_join

#2023 has a new database so I left those relationships alone and load them separately
#the 2024 database includes 2023 data so is filtered for 2024 only


### Load Witset Data ####

#from db v3: 2012 to 2022

nms <- names(read_excel("./data/Tag_Data_Coho.xlsx", n_max = 0))
ct <- ifelse(grepl("^AppliedColor", nms)|grepl("^Recaptured.Color", nms), "text", 
             ifelse(grepl("^AppliedTagNumber", nms)|grepl("^Recaptured.number", nms), 
                    "numeric","guess"))


witset.raw.upto22 <- rbind(read_excel("./data/Tag_Data_Sockeye.xlsx",
                                      .name_repair="universal",col_types = ct),
                           read_excel("./data/Tag_Data_Coho.xlsx",
                                      .name_repair="universal",col_types = ct),
                           read_excel("./data/Tag_Data_Chinook.xlsx",
                                      .name_repair="universal",col_types = ct),
                           read_excel("./data/Tag_Data_Steelhead.xlsx",
                                      .name_repair="universal",col_types = ct)) %>% 
  left_join(read_excel("./data/Tag_Data_Sample_Dates.xlsx",.name_repair="universal"), by="Sample_Id")

# nms.eff <- names(read_excel("Sampling_effort.xlsx", n_max = 0))
# ct.eff <- ifelse(grepl("^start_time", nms.eff), "datetime", 
#              ifelse(grepl("^end_time", nms.eff), "datetime","guess"))


#RH commented this out
#samplingeffort22 <- read_excel("./data/Sampling_effort.xlsx",.name_repair="universal") %>% 
 # left_join(read_excel("./data/Tag_Data_Sample_Dates.xlsx",.name_repair="universal"), 
  #          by=c("sample_ID"="Sample_Id"))



# from db v3: 2023 
#RH commented this out

#witset.raw.upto23 <- rbind(read_excel("./data/Tag_Data_Sockeye2023.xlsx",
 #                                     .name_repair="universal",col_types = ct),
 #                      read_excel("./data/Tag_Data_Chinook2023.xlsx",
 #                                      .name_repair="universal",col_types = ct),
  #                         read_excel("./data/Tag_Data_Steelhead2023.xlsx",
   #                                   .name_repair="universal",col_types = ct)) %>% 
  #left_join(read_excel("./data/Tag_Data_Sample_Dates2023.xlsx",.name_repair="universal"), by="Sample_Id")

#samplingeffort23 <- read_excel("./data/Sampling_effort2023.xlsx",.name_repair="universal") %>% 
 # left_join(read_excel("./data/Tag_Data_Sample_Dates2023.xlsx",.name_repair="universal"), by=c("sample_ID"="Sample_Id"))



#RH commented out 2025
#do not yet have raw data for QAQC:
#witset.raw.upto24 <- rbind(read_excel("./data/Tag_Data_Sockeye2024.xlsx",
 #                         read_excel("./data/Tag_Data_Coho2024.xlsx",
  #                                    .name_repair="universal",col_types = ct),
   #                        read_excel("./data/Tag_Data_Chinook2024.xlsx",
    #                                  .name_repair="universal",col_types = ct),
     #                      read_excel("./data/Tag_Data_Steelhead2024.xlsx",
      #                                .name_repair="universal",col_types = ct))%>%
#  left_join(read_excel("./data/Tag_Data_Sample_Dates2024.xlsx",.name_repair="universal"),
 #           by="Sample_Id") %>%
 # filter(sample_year %in% 2024)



#samplingeffort24 <- read_excel("./data/Sampling_effort2024.xlsx",.name_repair="universal") %>% 
 # left_join(read_excel("./data/Tag_Data_Sample_Dates2024.xlsx",.name_repair="universal"), 
 #           by=c("sample_ID"="Sample_Id")) %>% 
 # filter(sample_year %in% 2024)


#samplingeffort <- rbind(samplingeffort22,samplingeffort23, samplingeffort24) %>% 
 # mutate(start_time = ymd_hms(paste(substr(Sample_Date, 1,10),substr(start_time, 12,19)))) %>% 
#  mutate(end_time = ymd_hms(paste(substr(Sample_Date, 1,10),substr(end_time, 12,19)))) %>% 
 # mutate(duration.hrs = difftime(end_time,start_time,units = "hours"))

witset.raw.upto25 <- rbind(read_excel("./data/Tag_Data_Sockeye.xlsx",
                                      .name_repair="universal",col_types = ct),
                           read_excel("./data/Tag_Data_Coho.xlsx",
                                      .name_repair="universal",col_types = ct),
                           read_excel("./data/Tag_Data_Chinook.xlsx",
                                      .name_repair="universal",col_types = ct),
                           read_excel("./data/Tag_Data_Steelhead.xlsx",
                                      .name_repair="universal",col_types = ct))%>%
  left_join(read_excel("./data/Tag_Data_Sample_Dates.xlsx",.name_repair="universal"),
            by="Sample_Id") %>%
  filter(sample_year %in% 2025)



samplingeffort24 <- read_excel("./data/Sampling_effort.xlsx",.name_repair="universal") %>% 
  left_join(read_excel("./data/Tag_Data_Sample_Dates.xlsx",.name_repair="universal"), 
            by=c("sample_ID"="Sample_Id")) %>% 
  filter(sample_year %in% 2025)
witset.raw <- (witset.raw.upto25) 


#clean up and pair down dataset

witset <- witset.raw %>% 
  mutate(Sample_Date = as_date(Sample_Date)) %>% 
  mutate(tag.col=recode(AppliedColor,Orange="o",yellow="y",White="w",
                        Yellow="y",Green="g",`Light Green`="g",
                        `Light Orange`="lt.o",Pink="p",`Lime Green`="g",
                        Blue="b",Red="r")) %>% 
  mutate(recap.col=recode(Recaptured.Color,Orange="o",yellow="y",
                          White="w",Yellow="y",Green="g",
                          `Light Green`="g",`Light Orange`="lt.o",
                          Pink="p",`Lime Green`="g",Blue="b",Red="r")) %>%
  mutate(year = year(Sample_Date),
         new.tag = ifelse(is.na(tag.col)&is.na(AppliedTagNumber),NA,
                          paste0(tag.col,"-",AppliedTagNumber))) %>% #combines col letter and #
  mutate(recap.tag = ifelse(is.na(recap.col)&is.na(Recaptured.number),NA,
                            paste0(recap.col,"-",Recaptured.number))) %>% 
  mutate(tag.yr.sp = ifelse(!is.na(AppliedTagNumber), paste0(AppliedTagNumber,".",year,Species),
                            ifelse(!is.na(Recaptured.number),paste0(Recaptured.number,".",year,Species),NA))) %>% 
  #the following from Carl's script:
  mutate(AppliedTagNumberPresent = !is.na(AppliedTagNumber), #uses only those fish with tag number
         RecapturedTagNumberPresent=!is.na(Recaptured.number)) %>% 
  mutate(VentralClip = NULL, AdiposeClip = NULL) %>% 
  mutate(Year.Species = paste0(year,".",Species)) %>% 
  mutate(AppliedColor = tolower(AppliedColor),
         RecapturedColor = tolower(Recaptured.Color)) %>% 
  mutate(myTagColor = RecapturedColor, 
         myTagNumber = Recaptured.number) %>% #starts with recap # in this spot so if there is an applied tag it will overwrite
  mutate(myTagColor = ifelse(!is.na(AppliedColor),AppliedColor,myTagColor)) %>% 
  mutate(myTagNumber = ifelse(!is.na(AppliedColor),AppliedTagNumber,myTagNumber)) %>% 
  mutate(ISOweek = isoweek(Sample_Date)) %>% 
  mutate(SYT = paste(Species, year, myTagNumber, sep=".")) 
#Note that applied tag is in myTagNumber, not recap tag in cases of AR


rm(list = c("samplingeffort22","samplingeffort23","samplingeffort24", "ct","nms",
            "witset.raw.upto22", "witset.raw.upto23", "witset.raw.upto24"))

#### QA/QC each year ####

# to add: check number of records by day and by species to see if days were double-entered
# what is the ave/longest time between tagging and recapture? TBD
# Carl looked at this with the BTSPAS groupings

# for AR, are these included as new fish when tag replaced? Exclude entirely?



yr.select.QA <- 2025


#species records missing dates:

witset.raw %>% 
  filter(is.na(Sample_Date), sample_year %in% yr.select.QA)
# fixed orphan records

# # look for weird tag colours 
# unique(witset.raw$AppliedColor)
# unique(witset.raw$Recaptured.Color) #fixed some of the really weird coho records
# print.data.frame(witset.raw[which(witset.raw$Recaptured.Color %in% "Blue"),c("Sample_Date","Location_Code",
#                                                               "Species","Sex",
#                                                               "Recaptured.number")])
# 
#from Carl

# #any missing year
# xtabs(~Sample_Id+Species, data=witset[ is.na(witset$year),], exclude=NULL, na.action=na.pass)
# 
# xtabs(~year+TagStatus, data=witset[witset$Species=="CH",], exclude=NULL, na.action=na.pass)
# 
# # location of application or capture- should be "Campground" or "Canyon"
# xtabs(~Species+Location_Code, data=witset, exclude=NULL, na.action=na.pass)
# 
# # tag status - should be A, A2, AR, NA, R
# xtabs(~Species+TagStatus, data=witset, exclude=NULL, na.action=na.pass)
# 
# # year
# xtabs(~Species+year, data=witset, exclude=NULL, na.action=na.pass)
# 
# xtabs(~TagStatus+year+Species, data=witset, exclude=NULL, na.action=na.pass)
# 
# xtabs(~TagStatus+Location_Code, data=witset, exclude=NULL, na.action=na.pass)
# xtabs(~TagStatus+AppliedCaudalPunch+Species, data=witset, exclude=NULL, na.action=na.pass)
# 
# xtabs(~AppliedCaudalPunch+year+Species, data=witset, exclude=NULL, na.action=na.pass)
# 
# xtabs(~AppliedCaudalPunch+year, data=witset, exclude=NULL, na.action=na.pass)
# 
# # Look like RemovedColor and RemovedTagNumber are never used
# xtabs(~RemovedTagNumber, data=witset, exclude=NULL, na.action=na.pass)
# xtabs(~RemovedTagColor,  data=witset, exclude=NULL, na.action=na.pass)
# witset$RemovedTagNumber <- NULL
# witset$RemovedTagColor  <- NULL
# 
# # check the double tagged fish.
# select <- witset$TagStatus=="A2"
# sum(select)
# temp <- witset[select, c("year","Sample_Date","Location_Code","Species","TagStatus","AppliedColor","AppliedTagNumber","AppliedTagNumber2","Recaptured.Color","Recaptured.number","Comments.x")]
# temp <- temp[ order(temp$Species, temp$Sample_Date),]
# temp
# 
# # check for applied and recapture number field both non-NA
# xtabs(~is.na(AppliedTagNumber)+is.na(Recaptured.number), data=witset, exclude=NULL, na.action=na.pass)
# # Lots of records with AppliedTagNumber and RecapturedTagNumber are both NA - these must be captures of 
# # fish that are not tagged.
# # A few records where both fields are given
# select <- !is.na(witset$AppliedTagNumber) & !is.na(witset$Recaptured.number)
# sum(select)
# (temp <- witset[select,])
# #write.csv(temp, file="both-applied-recap-numbers.csv", row.names=FALSE)
# 
# 
# ## Tag status of NA is typically missing because fish is harvested but not always
# ## If not harvested, with a tag status of NA and a tag number present, we change to NA
# witset$TagStatus[ witset$TagStatus == "NA"] <- NA
# xtabs(~TagStatus + Harvested, data=witset, exclude=NULL, na.action=na.pass)


# ## sometimes tag status is missing (or set to NA), not harvested, and a tag number recorded
# ## e.g. ST 58023
# select <- is.na(witset$TagStatus) & !witset$Harvested & !is.na(witset$AppliedTagNumber)
# sum(select)
# temp <- witset[select, c("year","Sample_Date","Location_Code","Species","TagStatus","AppliedColor","AppliedTagNumber","Recaptured.Color","Recaptured.number","Comments.x")]
# witset$TagStatus[select]<- "A"
# witset$QA_Comments.x[select ] <- paste0(witset$QA_Comments.x[select], ";Changed tag status to A")

# ## CH uses punches to record marking information
# xtabs(~Species+AppliedCaudalPunch, data=witset, exclude=NULL, na.action=na.pass)
# xtabs(~TagStatus+AppliedCaudalPunch, data=witset, exclude=NULL, na.action=na.pass)
# xtabs(~Species+AppliedCaudalPunch+year, data=witset[is.na(witset$TagStatus),], exclude=NULL, na.action=na.pass)




# look for and correct duplicate new tags within each species:
tmp <- witset %>% 
  filter(!is.na(new.tag), year %in% yr.select.QA) %>% 
  mutate(tag.sp.year = paste0(new.tag,Species,year)) %>% 
  filter(Species %in% c("CO","SK"))
(tmp2 <- tmp[duplicated(tmp$tag.sp.year),] %>% 
    select(Sample_Date, Location_Code, Species, Counter, new.tag) %>% 
    arrange(Location_Code,Sample_Date))
#2015 CO: 11, all fixed
#2015 SK: 18, all fixed
#2018 SK: did not do yet
#2018 CO: could not fix g-65567 and 65556
#2019 CO: 8 records, could not fix canyon records 
#2020 SK: y-92871:y-92875 cannot be fixed
#2020 CO: B-1159 and G-62323 to G-62327 not fixable 
#2021 SK: y-4901 duplicate not fixable, the rest fixed
#2021 CO: B-53760 duplicate not fixable, the rest fixed
#2022: were 19 dupes, resolved most except two CO with missing tag number
#2023: were 95 dupes, 9 CO not easily resolved: B-7032,7305,7274,7281*,7898,8119,8251,52747,52751 
#2024: were 32 dupes, 2 SK not easily resolved
#2025: were 19 dupes, 5 total, 1 SK and 4 CO cannot easily resolve (SK: 7801, CO: 21058, 21688, 21689, 18789)

#tool for searching tag #s 
# witset[grep("66501",x = witset$AppliedTagNumber),]

#difference between those with tag status A, A2 and AR vs a number in AppliedTag
witset %>% 
  filter(year %in% yr.select.QA, Species %in% c("CO","SK")) %>% 
  filter(TagStatus %in% c("A","A2","AR")) %>% 
  nrow()

witset %>% 
  filter(year %in% yr.select.QA, Species %in% c("CO","SK")) %>% 
  filter(!is.na(AppliedTagNumber)) %>% 
  nrow()

witset %>% 
  filter(year %in% yr.select.QA, Species %in% c("CO","SK")) %>% 
  filter(TagStatus %in% c("A","A2","AR")& is.na(AppliedTagNumber)) %>% 
  select(Sample_Date,Location_Code,Counter, Species, TagStatus,AppliedColor,
         AppliedTagNumber)

# 2015: 13, all fixed
#none in 2018, 2019
# about 7 entries total > 2018. Reduced to 2
# 1 more in 2023
# 3 in 2024 - fixed
#3 in 2025 - fixed all. Discovered that 09/17 coho sheet was entered as SK, changed this


#difference between those with tag status R and AR vs 
# a number in RecapTagNumber and Color
witset %>% 
  filter(year %in% yr.select.QA, Species %in% c("CO","SK")) %>% 
  filter(TagStatus %in% c("R","AR")) %>% 
  nrow() #more tag status R/AR than recap field filled in for ~66 fish, 7 more in 2023

witset %>% 
  filter(year %in% yr.select.QA, Species %in% c("CO","SK")) %>% 
  filter(!is.na(Recaptured.Color)) %>% 
  nrow()

witset %>% 
  filter(year %in% yr.select.QA, Species %in% c("CO","SK")) %>% 
  filter(!is.na(Recaptured.number)) %>% 
  nrow()

witset %>% 
  filter(year %in% yr.select.QA, Species %in% c("CO","SK")) %>% 
  filter(!is.na(Recaptured.Color) & is.na(Recaptured.number)) %>% 
  select(Sample_Date,Location_Code,Counter, Species, TagStatus,Recaptured.Color,
         Recaptured.number)
# 10 fish where the tag number was not recorded but there is a tag colour.Fixed 5
# about 62 entries total, fixed some so now 46. 
# Legitimate to forget these though and just go with number,
# since most of them were batch-marked only when they should not have been and recorded
# inconsistently. This would mask some actual recaps but we are most interested in 
# tagged fish because they were for sure tagged and recaptured. Should mention this in 
# the methods though... In future, can use this R rate for tag loss rate, 
# and just use the recap tag number for the MR analysis
# in 2023 there was one SK missing tag number with tag color
# in 2024 they have many recap tag col missing, one not quickly resolvable 
# in 2025 1 recap with no tag number, was a tag loss recap that was not re-tagged, changed tag status to NA
# in 2025, 1 coho recap (tag number 132160) with no color - tag number misrecorded, not reconcileable. This tag doesn't exist



# orphan recap tags (that were never applied) - this version using tag status 
uniq.applied.tag <- witset %>% 
  filter(year %in% yr.select.QA) %>% 
  filter(!is.na(tag.yr.sp) & TagStatus %in% c("A","A2","AR")) %>%
  group_by(year) %>% 
  reframe(uniq.tag = unique(tag.yr.sp)) %>% 
  mutate(TagStatus = "A")

uniq.recap.tag <- witset %>% 
  filter(year %in% yr.select.QA) %>% 
  filter(!is.na(tag.yr.sp) & TagStatus %in% c("R")) %>% 
  group_by(year, Species) %>% 
  reframe(uniq.tag = unique(tag.yr.sp)) %>% 
  mutate(TagStatus = "R") %>% 
  left_join(uniq.applied.tag, by=c("year","uniq.tag")) %>% 
  filter(is.na(TagStatus.y))
uniq.recap.tag

witset[which(witset$tag.yr.sp %in% "94465.2015SK"),c("Counter","tag.yr.sp",
                                                     "Species","Sample_Date",
                                                     "TagStatus","Sex","ForkLength",
                                                     "Location_Code")]

#total orphan tags:
tot.recap.orphans <- uniq.recap.tag %>% 
  filter(Species %in% c("CO", "SK")) %>% 
  group_by(year, Species) %>% 
  summarize(orphan.recaps = length(Species))
tot.recap.orphans



#how many recaptures without a new tag record? This one using color-number combos
(new.recaps <- witset %>% 
    filter(year %in% yr.select.QA,Species %in% c("CO","SK")) %>% 
    filter(!is.na(recap.tag), 
           !(recap.tag %in% new.tag) )  %>% 
    select(Sample_Date, Location_Code, Species, Counter, recap.tag, Sex, ForkLength) %>% 
    arrange(Species, Location_Code, Sample_Date))

#2015: 1 CO unresolved 59848
# 2018: unsolved orphans: 59193,48052,6525,6506,65557
# 2019: all resolved
#there are 14 unresolvable recaps without tag applied in 2020
#there are 15 recaptures without a matching tag number in 2021
#canyon data not entered for SK on July 19th 2021- DONE
#need to fix database structure for A2 tags (so they don't get put in recaps)-DONE

#2020 CO: G-62576, B-45917, G-62502
#there are 10 recaptures without a matching tag number in 2021 CO
# most fixed, but B-53949 is an A2 (to fix)
# Could not solve remaining orphan recaps at campground in 2022 (4)
# Resolved CO canyon orphans in 2022 

#2023 31 unresolveables (some may be SK misID'd as CO or vice versa?:
#2023 SK: 4198, 9205 unresolvable,530,4528,4765,4040,4173,4194,4166
#2023 CO: 2164,6562,5446,4409,4468,4457,44100,4497,62228,3423,2354,424,3919

#2024 CO: 6 tags not resolvable, 4 from likely missing pages
#2024 SK: 4 tags not resolvable, 1 likely from missing page.

#2025 there are 10 recaptured tags without applied tag numbers 
#2025 2 CO unresolveable: 1741, 132160 both incorrectly recorded



#how many new tag numbers with no colour?
witset %>% 
  filter(!is.na(AppliedTagNumber),is.na(AppliedColor), year %in% yr.select.QA,
         Species %in% c("CO","SK")) %>% 
  select(Sample_Date, Counter, new.tag, Species, Location_Code)
# 1 tag with no colour, just a number in 2020 - unfixable
#77 missing colour of tag, just 1 in 2021-fixed, 
#had three (2 CO, 1ST)-all fixed. Just 5 between CH and ST
# 2023 none
# 2024 none
#2025 none

#how many new tag colours with no tag number?
(missing.applied.tagnum <- witset %>% 
    filter(!is.na(AppliedColor),is.na(AppliedTagNumber), year %in% yr.select.QA,Species %in% c("CO","SK")) %>% 
    select(year, Sample_Date, Counter, new.tag, Species, Location_Code) %>% 
    group_by(year, Species) %>% 
    summarize(no.applied.tag = length(Species)))

# 2 tags with no number in 2018
# 1 tag with no number, just a colour in 2020
#160 tags with no number, just a colour in 2021
# 4 tags with no number in 2022, could only fix 2
# 3 tags with no number in 2023, could fix 2, 1 SK remaining
# 5 SK tags in 2024 all fixed
#2025, 1 SK, fixed

#how many recap tag colours with no tag number?
(missing.recap.tagnum <- witset %>% 
    filter(!is.na(Recaptured.Color),is.na(Recaptured.number), year %in% yr.select.QA,Species %in% c("CO","SK")) %>% 
    select(year, Sample_Date, Counter, recap.tag, Species, Location_Code) %>% 
    group_by(year, Species) %>% 
    summarize(no.recap.tag = length(Species)))

#none in 2020
#160 tags with no number, just a colour; 
# 3 in 2021, all b/c recap tag number doesn't exist
# 1 in 2022, unfixable
# 6 in 2023, fixed 4, 2 remaining
# 1 SK in 2024, fixed
# 2025 1 SK, fixed

#how many recap tag numbers with no colour?
witset %>% 
  filter(!is.na(Recaptured.number),is.na(Recaptured.Color), year %in% yr.select.QA,Species %in% c("CO","SK")) %>% 
  select(year ,Sample_Date, Species, Counter, recap.tag)
#none in 2018
#one in 2019
#none in 2020
#none in 2021
#none in 2022
#5 CO in 2023. I could add blue here but the tag numbers don't make sense either
# 13 in 2024, all but one fixed
# 2025 - cannot reconcile 1 (tag number 132160) misrecorded tag number (doesn't exist, too many digits), don't know what colour this is 


#Check if the tag status is recorded incorrectly:
#looking for 1. Tagstatus A, A2, AR does not have col or # in applied columns
#     2. TagStatus AR, R does not have col or # in recap cols
#     3. TagStatus A, AR, A2 with harvested checked.

no.tag.number <- witset %>% 
  filter(year %in% yr.select.QA) %>% 
  filter(Species %in% c("CO","SK")) %>% 
  mutate(bad.tagstatus.applied = ifelse(TagStatus %in% c("A","A2","AR")&
                                          is.na(AppliedTagNumber)&is.na(AppliedColor), "bad",NA)) %>% 
  mutate(bad.tagstatus.recap = ifelse(TagStatus %in% c("R","AR")&
                                        is.na(Recaptured.number)&is.na(Recaptured.Color), "bad",NA)) %>% 
  mutate(bad.tagstatus.harvest = ifelse(TagStatus %in% c("A","A2","AR")&
                                          Harvested %in% TRUE, "bad",NA)) %>% 
  select(year,Sample_Date, Counter,Species,TagStatus,ForkLength,
         bad.tagstatus.applied,bad.tagstatus.recap,
         bad.tagstatus.harvest) %>% 
  filter(!is.na(bad.tagstatus.recap)) %>% 
  group_by(year, Species) %>% 
  summarize(bad.tagstatus.applied=length(which(!is.na(bad.tagstatus.applied))),
            bad.tagstatus.recap=length(which(!is.na(bad.tagstatus.recap))),
            bad.tagstatus.harvest=length(which(!is.na(bad.tagstatus.harvest))))
no.tag.number
#49 cases where tag status was recorded as A, A2, or AR but no tag number 
# or colour. Just 1 in 2021- fixed. None in 2020, 2022 for CO, SK
# Most issues are with Recap tag number missing. 
#2023 some of these unresolved for SK - one a fumble fish, another a tag loss that wasn't retagged
#   CO - 3 lost tags, 2 re-applied (ARs) and 1 not
#2019 last 5 not resolveable
#2024 
#2025 none

#### Toboggan data ####

nms <- names(read_excel("./data/TobogganFenceData_MASTER-copy27-Feb-2025.xlsx", 
                        sheet = "IndividualFish",n_max = 0))
ct <- ifelse(grepl("^poh_length_mm", nms)|grepl("^total", nms)|grepl("^recap_tag_number", nms), "numeric",
             ifelse(grepl("^recap_caudal_punch",nms),"text",
                    ifelse(grepl("^fumble_fish",nms),"logical","guess")))


tobog.raw <- read_excel("./data/TobogganFenceData_MASTER-copy27-Feb-2025.xlsx",
                        sheet = "IndividualFish", col_types = ct) %>% 
  filter(species %in% "co") %>% 
  mutate(date = as_date(date), julian = yday(date), 
         appr.date = as_date(julian, origin = ymd("2025-01-01"))) %>% 
  mutate(species = toupper(species)) %>% 
  mutate(total = ifelse(is.na(total), 1, total)) %>% #could be corrected in database
  mutate(FL = as.numeric(fork_length_mm)/10) %>% 
  mutate(POH = as.numeric(poh_length_mm)/10) %>% 
  mutate(gender = case_when(mark_gender %in% c("wf","af")~"F",
                            mark_gender %in% c("wm","am","wj","aj")~"M")) %>% 
  mutate(recap_tag_colour = tolower(recap_tag_colour)) %>% 
  mutate(witset.taglost = ifelse(recap_caudal_punch %in% c("top","bottom","yes")&
                                   (is.na(recap_tag_colour)&is.na(recap_tag_number)),T,F)) %>% #could be added to tobog database as separate field
  mutate(total.hatchery = ifelse(mark_gender %in% c("af","am","aj"), total,NA)) %>% 
  mutate(total.wild = ifelse(mark_gender %in% c("wf","wm","wj"), total,NA)) %>% 
  #mutate(recap_tag_colour = ifelse(tag_origin_code %in% "drake",NA,recap_tag_colour)) %>% #figured out these were just re-used tags from Drake
  #mutate(recap_tag_number = ifelse(tag_origin_code %in% "drake",NA,recap_tag_number)) %>% 
  mutate(remove = ifelse(recap_tag_colour %in% "orange" & year %in% c(2022,2024),T,
                         ifelse(recap_tag_colour %in% "pink" & year %in% 2020,T,NA))) %>% 
  filter(is.na(remove))#this last filter to exclude rows of fish that were tagged, flushed and then were recaptured.

# What is a recap from toboggan?:
# added tag colours back to 2015 

tobog.raw %>% 
  group_by(year) %>% 
  summarize(total.tag.col = length(which(recap_tag_colour %in% c("blue","green","yellow"))),
            total.tag.num = length(which(!is.na(recap_tag_number))),
            total.fumbles = length(which(fumble_fish %in% T))) %>% 
  mutate(calc.fumbles = total.tag.col - total.tag.num)

tobog <- tobog.raw %>%
  mutate(origin = ifelse(recap_tag_colour %in% c("blue","green","yellow"), 1,NA)) %>%
  mutate(recap_tag_number = ifelse(origin %in% 1, as.numeric(recap_tag_number),NA)) %>%
  filter(recap_tag_colour %in% c("blue","green","yellow",NA))


#this is still duplicated in witset.R
### QAQC Toboggan Data ####

#to do: remove orange tag recaptures at the fence, since these had
# a tag applied and somehow got downstream to come up again. 
# So they should not be counted again. - DONE

yr.select.QA

# TBC tag recaps to remove from recap list
# also remove similar untagged component? And why is 2024 different?


tobog %>% 
  group_by(year) %>% 
  summarize(total.tbctagsapplied = length(which(!is.na(tob_tag))),
            recaps.tbctags = length(which(recap_tag_colour %in% c("orange","pink"))),
            #percent.tbctags.recapped = recaps.tbctags/total.tbctagsapplied*100,
            recaps.witset = length(which(!is.na(origin))),
            total.notrecaps = length(which(recap_tag_colour %in% c(NA))))
#TBC tag recaps should now be zero (removed above)


