# Advent of Code Day 2
# Part 1

## Read in the file
fileName<-"Data/day02.txt"
data<-read.table(fileName,col.names=c("instructions"))

instructions<-unlist(strsplit(data$instructions,""))

instructions<-c("r",instructions)

loop<-c("r","o","y","g","b","v")

## create distance matrix
distances<-data.frame(
  x=rep(loop,each=6),
  y=rep(loop,times=6),
  dist=0
)

# r o y g b v

for(i in 1:nrow(distances)){
  startloc<-which(loop==distances$x[i])
  endloc<-which(loop==distances$y[i])
  if(startloc<endloc){
    distances$dist[i]<-endloc-startloc
  } else {
    distances$dist[i]<-endloc+6-startloc
  }
}

totdist<-0
for(i in 1:(length(instructions)-1)){
  totdist<-totdist+distances$dist[distances$x==instructions[i] & distances$y==instructions[i+1]]
}

totdist

########
#Part 2

neworder<-instructions[1]
instructions<-instructions[-1]

while(length(instructions)>0){
  currentStart<-neworder[length(neworder)]
  furthest<-distances$y[distances$x==currentStart][order(distances$dist[distances$x==currentStart],decreasing = T)]
  for(f in 1:length(furthest)){
    if(sum(instructions==furthest[f])>0){
      move<-which(instructions==furthest[f])[1]
      neworder<-c(neworder,instructions[move])
      instructions<-instructions[-move]
      break
    }
  }
}

totdist<-0
for(i in 1:(length(neworder)-1)){
  totdist<-totdist+distances$dist[distances$x==neworder[i] & distances$y==neworder[i+1]]
}

totdist
