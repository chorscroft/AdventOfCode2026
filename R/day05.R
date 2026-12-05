# Advent of Code Day 5
# Part 1

## Read in the file
fileName<-"Data/day05.txt"
data<-read.table(fileName,col.names=c("buttons"))

## clean up
for (i in 1:nrow(data)){
  data$buttons[i]<-substr(data$buttons[i],2,nchar(data$buttons[i])-1)
}

nbuttons<-nrow(data)

## Define functions
append<-function(x,a){
  if(x=="0"){
    x<-a
  } else {
    x<-paste0(x,a)
  }
}
multiply<-function(x,a){
  x<-as.character(as.numeric(x)*as.numeric(a))
  return(x)
}
divide<-function(x,a){
  x<-as.character(floor(as.numeric(x)/as.numeric(a)))
  return(x)
}
replace<-function(x,a,b){
  x<-unlist(strsplit(x,""))
  x[x==a]<-b
  x<-paste0(x,collapse = "")
  return(x)
}
oct<-function(x){
  x<-as.character(as.octmode(as.numeric(x)))
  return(x)
}
bksp<-function(x){
  x<-substr(x,1,nchar(x)-1)
  if(x==""){
    x<-"0"
  }
  return(x)
}
buttonpush<-function(x,f){
  if(data$buttons[f]=="oct"){
    x<-oct(x)
  } else if(data$buttons[f]=="bksp"){
    x<-bksp(x)
  } else if(nchar(data$buttons[f])==1){
    x<-append(x,data$buttons[f])
  } else if(substr(data$buttons[f],1,1)=="*"){
    x<-multiply(x,substr(data$buttons[f],2,2))
  } else if(substr(data$buttons[f],1,1)=="/"){
    x<-divide(x,substr(data$buttons[f],2,2))
  } else {
    x<-replace(x,substr(data$buttons[f],1,1),substr(data$buttons[f],4,4))
  }
  return(x)
}



results<-0
## one button press
for(i in 1:nbuttons){
  x<-"0"
  x<-buttonpush(x,i)
  results<-unique(c(results,as.numeric(x)))
}
##two button presses
for(i in 1:nbuttons){
  for(j in 1:nbuttons){
    x<-"0"  
    x<-buttonpush(x,i)
    x<-buttonpush(x,j)
    results<-unique(c(results,as.numeric(x)))
  }
}
##three button presses
for(i in 1:nbuttons){
  for(j in 1:nbuttons){
    for(k in 1:nbuttons){
      x<-"0"  
      x<-buttonpush(x,i)
      x<-buttonpush(x,j)
      x<-buttonpush(x,k)
      results<-unique(c(results,as.numeric(x)))
    }
  }
}

## Get result
result<-sum(results)
result

########################################################################
## Part 2

## Read in the file
fileName<-"Data/day05.txt"
data<-read.table(fileName,col.names=c("buttons"))

## clean up
for (i in 1:nrow(data)){
  data$buttons[i]<-substr(data$buttons[i],2,nchar(data$buttons[i])-1)
}

nbuttons<-nrow(data)

## Define functions
append<-function(x,a){
  if(x=="0"){
    x<-a
  } else if(nchar(x)<4){
    x<-paste0(x,a)
  }
  return(x)
}
multiply<-function(x,a){
  newx<-as.character(as.numeric(x)*as.numeric(a))
  if(nchar(newx)>4){
     return(x)
  } else {
    return(newx)
  }
}
divide<-function(x,a){
  x<-as.character(floor(as.numeric(x)/as.numeric(a)))
  return(x)
}
replace<-function(x,a,b){
  x<-unlist(strsplit(x,""))
  x[x==a]<-b
  x<-paste0(x,collapse = "")
  return(x)
}
oct<-function(x){
  newx<-as.character(as.octmode(as.numeric(x)))
  if(nchar(newx)>4){
    return(x)
  } else {
    return(newx)
  }
}
bksp<-function(x){
  x<-substr(x,1,nchar(x)-1)
  if(x==""){
    x<-"0"
  }
  return(x)
}
buttonpush<-function(x,f){
  if(data$buttons[f]=="oct"){
    x<-oct(x)
  } else if(data$buttons[f]=="bksp"){
    x<-bksp(x)
  } else if(nchar(data$buttons[f])==1){
    x<-append(x,data$buttons[f])
  } else if(substr(data$buttons[f],1,1)=="*"){
    x<-multiply(x,substr(data$buttons[f],2,2))
  } else if(substr(data$buttons[f],1,1)=="/"){
    x<-divide(x,substr(data$buttons[f],2,2))
  } else {
    x<-replace(x,substr(data$buttons[f],1,1),substr(data$buttons[f],4,4))
  }
  return(x)
}


presses<-1
results<-0
while(length(presses)>0){
  stopiterate<-F
  ## do presses
  if(length(presses)>1){
    x<-c(x,buttonpush(x[length(x)],presses[length(presses)]))
    
    if(x[length(x)]!=x[length(x)-1] && x[length(x)]!=0 && sum(results==x[length(x)])==0){
      results<-c(results,as.numeric(x[length(x)]))
    } else {
      stopiterate<-T
    }
  } else {
    print.default(presses)
    x<-"0"
    x<-buttonpush(x,presses)
    results<-unique(c(results,as.numeric(x)))
  }
  
  ## iterate presses
  if(stopiterate==T){
    x<-x[-length(x)]
    while(T){
      presses[length(presses)]<-presses[length(presses)]+1
      if(length(presses)>0 && presses[length(presses)]>nbuttons){
        presses<-presses[-length(presses)]
        x<-x[-length(x)]
      } else {
        break
      }
    }
  } else {
    presses<-c(presses,1)
  }
}

## Get result
result<-sum(results)
result


