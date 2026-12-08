#the bird and bat analysis

library(readxl)
library(tidyverse)

birdbat <- read_excel("BES Data/Birds & Bats/birdbat.xlsx", 
                      sheet = "Associated Occurrences")
View(birdbat)

#first have to clean it up, lots of spells mistakes 
wrong <- c("Coloeus monedula ","Corvus monedula","Corvus modedula","Periparus ater ","Certhia familaris",
           "Fringillia coelebs","Fingillia coelebs","Fingilla coelebs","Phylloscopus collybita ",
           "Phyloscopus inornatus","Turdus illiacus","Motacilla cinerea ","Tachybatus ruficollis",
           "Nyctalus noctula ","Pipistellus pipistrellus","Pipistrellus pipistrellus ","Pipistrellus pygmaeus ",
           "Plectos auritus","Plectous auritus ","Plectous austriacus","Pleoctus austriacus","Myotis natterei")
right <- c("Coloeus monedula","Coloeus monedula","Coloeus monedula","Periparus ater","Certhia familiaris",
           "Fringilla coelebs","Fringilla coelebs","Fringilla coelebs","Phylloscopus collybita",
           "Phylloscopus inornatus","Turdus iliacus","Motacilla cinerea","Tachybaptus ruficollis",
           "Nyctalus noctula","Pipistrellus pipistrellus","Pipistrellus pipistrellus","Pipistrellus pygmaeus",
           "Plecotus auritus","Plecotus auritus","Plecotus austriacus","Plecotus austriacus","Myotis nattereri")
for(i in 1:length(wrong)){
  birdbat$scientificName[which(birdbat$scientificName==wrong[i])] <- right[i]
}

#graph 1 audiomoth bird detections
birds <- birdbat[which(substr(birdbat$occurrenceID,4,11)=="BBS-AUBI" & birdbat$occurrenceStatus==1 & !is.na(birdbat$scientificName)),]
#NS = north slope, SS = south slope
birds$hill <- "South slope"
birds$hill[which(substr(birds$occurrenceID,1,2)=="NS")] <- "North slope"

#number of recordings each species detected in on each hill
bird.tab <- xtabs(~ scientificName + hill, data=birds)
bird.tab <- bird.tab[which(rowSums(bird.tab) >= 3),]    
bird.tab <- bird.tab[order(rowSums(bird.tab)),]         
bird.tab

par(mar=c(5,10,3,1))
barplot(t(bird.tab), horiz=TRUE, las=1, cex.names=0.6, col=c("#56B4E9","#E69F00"),
        legend.text=TRUE, args.legend=list(x="bottomright", cex=0.8),
        xlab="Number of Recordings with Detections", main="Audiomoth Bird Detections per Hill")

#Graph 2  bat detections
bats <- birdbat[which(substr(birdbat$occurrenceID,4,11)=="BBS-AUBA" & birdbat$occurrenceStatus==1 & !is.na(birdbat$scientificName)),]

#remove speciesnot found in arran
not_arran <- c("Plecotus austriacus",   
               "Nyctalus noctula")      
bats <- bats[!bats$scientificName %in% not_arran, ]

bats$hill <- "South slope"
bats$hill[which(substr(bats$occurrenceID,1,2)=="NS")] <- "North slope"

bat.tab <- xtabs(~ scientificName + hill, data=bats)
bat.tab <- bat.tab[order(rowSums(bat.tab)),]
bat.tab

par(mar=c(5,8,3,1))
barplot(t(bat.tab), horiz=TRUE, las=1, cex.names=0.7, col=c("#56B4E9","#E69F00"),
        legend.text=TRUE, args.legend=list(x="bottomright", cex=0.8),
        xlab="Number of Recordings with Detections", main="Audiomoth Bat Detections per Hill")

#graph 3 point and count detections
#mistake with data point and counts not specifying which hillside on so have to manually
#Specifying north hill
north.events <- c("BBS-PC-149-1","BBS-PC-149-2","BBS-PC-159-4","BBS-PC-159-5","BBS-PC-159-6","BBS-PC-159-7")

#Keep the point and count records
pc <- birdbat[which(substr(birdbat$occurrenceID,1,6)=="BBS-PC" & !is.na(birdbat$scientificName)),]
pc$n <- as.numeric(pc$individualCount)

pc$hill <- "South slope"
pc$hill[which(pc$eventID %in% north.events)] <- "North slope"

##Total individuals of each species on each hill
pc.tab <- xtabs(n ~ scientificName + hill, data=pc)
pc.tab <- pc.tab[order(rowSums(pc.tab)),]
pc.tab

par(mar=c(5,10,3,1))
barplot(t(pc.tab), horiz=TRUE, las=1, cex.names=0.7, col=c("#56B4E9","#E69F00"),
        legend.text=TRUE, args.legend=list(x="bottomright", cex=0.8),
        xlab="Individuals", main="Point and Count Bird Detections on each Hill")
