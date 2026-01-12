library(jsonlite)
library(tidyverse)
# library(progress)
#jsonlite is to convert JavaScript to R (or vice versa). 
#JSON is for sending and storing data across computers
#so this 'preprocessing' is to prepare the data from the online experiment to be 
#brought into R to be analysed

#troubleshooting note:
#R prefers '/' to '\' in paths

# path for data
path <- "C:/Users/roisin/Box/FakeFace3"

# JsPsych Experiment ----------------------------


files <- list.files(path, pattern = "*.csv")

# Progress bar
# progbar <- progress_bar$new(total = length(files))

#first step is creating the empty dataframes
alldata <-  data.frame()
alldata_task <-  data.frame()
#initialises the storage- throughout the code these dataframes accumulate data
#framework supports anonymisation 
#as who participants are is separated from what they did

#iterator variable to go through each file and log this progress to the console
for (file in files){
  # file <- "4ljjkg37z7.csv"
  # progbar$tick()
  rawdata <- read.csv(paste0(path, "/", file))
  message(paste("\nProcessing:", file))
  #message() gives console feedback so as it loads through participants
  #I can see this happening in real time
  
  # PARTCIPANT DATA ====================================================================================
  
  # Initialize participant-level data
  dat <- rawdata[rawdata$screen == "browser_info", ]
  #filters browser info to focus on participant data
  
  participant <- gsub(".csv", "", rev(strsplit(file, "/")[[1]])[1]) # Filename without extension
  #uses filename as unique identifier rather than participant id
  
  #normalises heterogenous metadata into consistent columns 
  data_ppt <- data.frame(
    Participant = participant,
    Experiment_StartDate = as.POSIXct(paste(dat$date, dat$time), format = "%d/%m/%Y %H:%M:%S"),
    #gets when the participant did the experiment 
    #the % just parses the string into a timestamp, not the modulus operator
    Experiment_Duration = rawdata[rawdata$screen == "demographics_debrief", "time_elapsed"] / 1000 / 60,
    Browser_Version = paste(dat$browser, dat$browser_version),
    Mobile = dat$mobile,
    Platform = dat$os,
    Screen_Width = dat$screen_width,
    Screen_Height = dat$screen_height
  )
  
  #
  demog <- jsonlite::fromJSON(rawdata[rawdata$screen == "demographic_questions", ]$response)
  #square brackets subset the dataframe- booleans output (due to ==) to filter for when screen = demographic Qs...
  #then taking the response column...
  
  # Gender
  demog$Gender <- ifelse(demog$Gender == "other", demog$`Gender-Comment`, demog$Gender)
  demog$`Gender-Comment` <- NULL
  
  # Ethnicity
  demog$Ethnicity <- ifelse(!is.null(demog$Ethnicity), demog$Ethnicity, NA)
  demog$Ethnicity <- ifelse(demog$Ethnicity == "other", demog$`Ethnicity-Comment`, demog$Ethnicity)
  demog$`Ethnicity-Comment` <- NULL
  
  #Sexual orientation
  demog$SexualOrientation <- ifelse(!is.null(demog$SexualOrientation), demog$SexualOrientation, NA)
  demog$SexualOrientation <- ifelse(demog$SexualOrientation == "other", demog$`SexualOrientation-Comment`, demog$SexualOrientation)
  demog$`SexualOrientation-Comment` <- NULL
  
  demog <- as.data.frame(demog)
  data_ppt <- cbind(data_ppt, demog)
  
  # Fiction Feedback
  #initialises (set the default of) logical flags as FALSE
  fb <- jsonlite::fromJSON(rawdata[rawdata$screen == "fiction_feedback1","response"])
  data_ppt$Feedback_BigDifferenceRealAI <- FALSE
  data_ppt$Feedback_SmallDifferenceRealAI <- FALSE
  data_ppt$Feedback_NoDifferenceRealAI <- FALSE
  data_ppt$Feedback_LabelsNotCorrect <- FALSE
  data_ppt$Feedback_LabelsReversed <- FALSE
  data_ppt$Feedback_LabelsAllPhotos <- FALSE
  data_ppt$Feedback_LabelsAllAI <- FALSE
  data_ppt$Feedback_ConfidenceReal <- NA
  data_ppt$Feedback_ConfidenceFake<- NA
  
  #grepl() detects keywords in feedback text to flip ones to TRUE as required
  #each P in one condition based on likert scale selection
  if ("Feedback_2" %in% names(fb)) {
    if (any(grepl("was obvious", fb$Feedback_2))) {
      data_ppt$Feedback_BigDifferenceRealAI <- TRUE
    }
    if (any(grepl("was subtle", fb$Feedback_2))) {
      data_ppt$Feedback_SmallDifferenceRealAI <- TRUE
    }
    if (any(grepl("any difference", fb$Feedback_2))) {
      data_ppt$Feedback_NoDifferenceRealAI <- TRUE
    }
    if (any(grepl("not always correct", fb$Feedback_2))) {
      data_ppt$Feedback_LabelsNotCorrect <- TRUE
    }
    if (any(grepl("labels were reversed", fb$Feedback_2))) {
      data_ppt$Feedback_LabelsReversed <- TRUE
    }
    if (any(grepl("images were photos", fb$Feedback_2))) {
      data_ppt$Feedback_LabelsAllPhotos <- TRUE
    }
    if (any(grepl("images were AI-generated", fb$Feedback_2))) {
      data_ppt$Feedback_LabelsAllAI <- TRUE
    }
  }
  if (!is.null(fb$Feedback_2_ConfidenceReal)) {
    data_ppt$Feedback_ConfidenceReal <- fb$Feedback_2_ConfidenceReal
  }
  if (!is.null(fb$Feedback_2_ConfidenceFake)) {
    data_ppt$Feedback_ConfidenceFake <- fb$Feedback_2_ConfidenceFake
  }
  
  
  # Experiment Feedback
  #ifelse handles missing data
  #standardises optional feedback into consistent numeric categories
  fb_exp <- jsonlite::fromJSON(rawdata[rawdata$screen == "experiment_feedback", "response"])
  data_ppt$Experiment_Enjoyment <- ifelse(is.null(fb_exp$Feedback_Enjoyment), NA, fb_exp$Feedback_Enjoyment)
  data_ppt$Experiment_Quality <- ifelse(is.null(fb_exp$Feedback_Quality), NA, fb_exp$Feedback_Quality)
  data_ppt$Experiment_Unusual <- ifelse(is.null(fb_exp$Feedback_Unusual), NA, fb_exp$Feedback_Unusual)
  data_ppt$Experiment_PerceptionChange <- ifelse(is.null(fb_exp$Feedback_Unusual), NA, fb_exp$Feedback_Unusual)
  data_ppt$Experiment_Feedback <- ifelse(is.null(fb_exp$Feedback_Text), NA, fb_exp$Feedback_Text)
  
  
  # Questionnaires ==========================================================================
  bait <- as.data.frame(jsonlite::fromJSON(rawdata[
    rawdata$screen == "questionnaire_bait",
    "response"
  ]))
  data_ppt <- cbind(data_ppt, bait)
  if(!"BAIT_AI_Use" %in% names(bait)) {
    data_ppt$BAIT_AI_Use <- NA
  }
  
  mist <-jsonlite::fromJSON(rawdata[rawdata$screen == "questionnaire_MIST","response"])
  mist <- mist[!sapply(mist, is.null)]
  data_ppt <- cbind(data_ppt, mist)

  #sapply() removes empty responses
  BRS <- jsonlite::fromJSON(rawdata[rawdata$screen == "questionnaire_BRS","response"])
  BRS <- BRS[!sapply(BRS, is.null)]
  data_ppt <- cbind(data_ppt, BRS)
  
  # Task=====================================================================================
  
  # phase 1
  #setting the stimuli metadata
  cue1 <- rawdata[rawdata$screen == "fiction_cue", ]
  #in dataframe creation, the part before the comma is what I want for the row
  #so this means only include information in which screen data were 'fiction cue here
  #because it's after the comma, all column data is kept for now
  img1 <- rawdata[rawdata$screen == "fiction_image1", ]
  resp1 <- lapply(
    rawdata[rawdata$screen == "fiction_ratings1", "response"],
    \(x) {
      y <- jsonlite::fromJSON(x, simplifyVector = TRUE)
      y <- as.list(y)
      
      # Keep only the 4 columns you care about
      fields <- c("Attractiveness", "Beauty", "Symmetry", "AttentionCheck")
      
      # Fill missing ones with NA
      for (nm in fields) {
        if (!nm %in% names(y) || length(y[[nm]]) == 0) {
          y[[nm]] <- NA
        }
      }
      
      # Return as one-row data frame
      as.data.frame(y[fields], stringsAsFactors = FALSE)
    }
  )
  resp1 <- do.call(rbind, resp1)
  
  img2 <- rawdata[rawdata$screen == "fiction_image2", ]
  resp2 <- sapply(
    rawdata[rawdata$screen == "fiction_ratings2", "response"],
    \(x) {
      dat <- jsonlite::fromJSON(x)
      dat$Instructions <- NULL
      as.data.frame(dat)
    },
    simplify = FALSE,
    USE.NAMES = FALSE
  )
  resp2 <- do.call(rbind, resp2)
  
  # Make sure no skipping occured
  if (!all(img1$response == "null")) {
    print("Responses not all null!")
    break
  }

  #next up, trial-level record
  data_task <- data.frame(
    Participant = participant,
    Condition = cue1$condition,
    Item = img1$item,
    Trial1 = img1$trial_number,
    CueColor = tools::toTitleCase(cue1$color),
    ScreenWidth = img1$window_width,
    ScreenHeight = img1$window_height,
    Attractiveness  = resp1$Attractiveness,
    Beauty  = resp1$Beauty,
    Symmetry = resp1$Symmetry
  ) |> 
    #merging stimuli across phases for different fiction stimuli for comparison
    merge(
      data.frame(
        Item = img2$item,
        Trial2 = img2$trial_number,
        Reality = resp2$Reality
      ),
      sort = FALSE
    )
  
  # Attention check
  #codes whether participants passed the attention check
  taskchecks <- ifelse(is.na(resp1$AttentionCheck), NA, 0)
  taskchecks <- ifelse(resp1$AttentionCheck =="AI-Generated" & cue1$condition == "Fiction", 1, taskchecks)
  taskchecks <- ifelse(resp1$AttentionCheck=="Photograph" & cue1$condition == "Reality", 1, taskchecks)
  data_ppt$Task_AttentionCheck <- mean(taskchecks, na.rm = TRUE)
  #quantified attention is calculated as an average value for each participant
  
  # check column differences
  setdiff(names(alldata), names(data_ppt))  # columns in df1 but not in df2
  setdiff(names(data_ppt), names(alldata))  # columns in df2 but not in df1

  # Save all
  alldata <- rbind(alldata, data_ppt)
  alldata_task <- rbind(alldata_task, data_task)
}

#checking for duplciates
if (nrow(alldata[duplicated(alldata), ]) > 0) {
  stop("Duplicates detected!")
}

# Anonymize ---------------------------------------------------------------
#this process generates sequential temporal data (orders the data by time, in order)
#this replaces original identifiers 
alldata$ID <- NULL
alldata$AttentionScore <- NULL

# Generate IDs
ids <- paste0("S", format(sprintf("%03d", 1:nrow(alldata))))
# Sort Participant according to date and assign new IDs
names(ids) <- alldata$Participant[order(alldata$Experiment_StartDate)]
# Replace IDs
alldata$Participant <- ids[alldata$Participant]
alldata_task$Participant <- ids[alldata_task$Participant]
alldata_task <- alldata_task[, c(2,3,1,4,5,6,7,8,9,10,11,12)]


write.csv(alldata, file = "rawdata_participants.csv", row.names = FALSE)
write.csv(alldata_task, file = "rawdata_task.csv", row.names = FALSE)




#notes
# -demog - duration
# -condition (control, ....)
# -total/means/sum of scores for questionnaires 
# -