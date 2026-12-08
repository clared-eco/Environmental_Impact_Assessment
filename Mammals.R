#graph creation for mammal data, observations and camera traps
library(readxl)

#loading stuff
mam <- Mammals

#organizing: NS = North hill SS = South hill 
mam$hill <- "South hill"
mam$hill[which(substr(mam$eventID,1,2)=="NS")] <- "North hill"

#camera traps per hillside
table(mam$ScientificName, mam$hill)

barplot(table(mam$ScientificName, mam$hill), col=c("#56B4E9","#009E73","#E69F00"),
        legend.text=TRUE, args.legend=list(x="topright", cex=0.8), ylim=c(0,20),
        xlab="Hill", ylab="# of Camera Trap Records", main="Mammals Detected on Each Hill")
