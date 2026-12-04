# Advent of Code Day 3
# Part 1

## Read in the file
fileName<-"Data/day03.txt"
data<-read.table(fileName,col.names=c("forest"),comment.char="")

forest<-NULL
for (i in 1:nrow(data)){
  row<-unlist(strsplit(data$forest[i],""))
  forest<-cbind(forest,row)
}


frow<-nrow(forest)
fcol<-ncol(forest)

result<-0
for(i in 1:(frow-1)){
  for(j in 1:(fcol-1)){
    if(forest[i,j]=="#"){
      for(k in 1:min(frow-i,fcol-j)){
        if(forest[i+k,j]=="#" && forest[i,j+k]=="#" && forest[i+k,j+k]=="#"){
          result<-result+1
        }
      }
    }
  }
}

result

## Part 2

result<-0
for(i in 1:(frow-1)){
  for(j in 1:(fcol-1)){
    if(forest[i,j]=="#"){
      for(k in 1:min(frow-i,fcol-j)){
        for(l in 0:min(j-1,max(frow-i-k,0))){ ##Offset
          if(forest[i+k,j-l]=="#" && forest[i+l,j+k]=="#" && forest[i+k+l,j+k-l]=="#"){
            result<-result+1
          }
        }
      }
    }
  }
}

result
