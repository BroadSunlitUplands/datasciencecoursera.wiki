state<-"TX"
outcome<-"heart attack"

best <- function(state,outcome){
  
  '%notin%' <- function(x,y) !(x %in% y)

  # Read outcome data

  data <- read.csv("outcome-of-care-measures.csv", stringsAsFactors=FALSE)
  data <- data[c(2,7,11,17,23)]
  colnames(data) <-c("Hospital", "State", "HeartAttack", 
                     "HeartFailure", "Pneumonia")
  outcome_list<-c("heart attack", "Heart attack", "Heart Attack", 
                  "heart failure", "Heart failure", "Heart Failure",
                  "pneumonia", "Pneumonia")
  ha<-c("heart attack", "Heart attack", "Heart Attack")
  hf<-c("heart failure", "Heart failure", "Heart Failure")
  hp<-c("pneumonia", "Pneumonia")

  data$HeartAttack <-as.numeric(data$HeartAttack)
  data$HeartFailure <-as.numeric(data$HeartFailure)
  data$Pneumonia <-as.numeric(data$Pneumonia)

  # Check that state and outcome are valid

  if (outcome %notin% outcome_list) stop ("Invalid outcome")
  if (state %notin% state.abb) stop ("Invalid state")

  # Return hospital name in that state with lowest 30-day death rate

  data <- data[which(data$State==state),]

  if (outcome %in% ha){
    data2 <- data[!is.na(data$HeartAttack),]
    sorted_data <- data2[ order(data2[,3],data2[,1]),]
    sorted_data <- sorted_data[c(1,3)]
  }

  if (outcome %in% hf){
    data2 <- data[!is.na(data$HeartFailure),]
    sorted_data <- data2[ order(data2[,4], data2[,1]),]
    sorted_data <- sorted_data[c(1,4)]
  }

  if (outcome %in% hp){
    data2 <- data[!is.na(data$Pneumonia),]
    sorted_data <- data2[ order(data2[,5], data2[,1]),]
    sorted_data <- sorted_data[c(1,5)]
  }

  sorted_data
  blaha <- head(sorted_data)
  blah <- suppressWarnings(blaha)
  blah

}
