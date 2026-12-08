#bogs and benthic invertebrates
library(tidyverse)
library(readxl)
Bbog <- read_excel("BES Data/Bog & Benthic/bog.xlsx", 
                  sheet = "Associated Occurrences")
View(Bbog)

#cleaning up the data a bit
Bbog <- as.data.frame(Bbog)
bog <- Bbog[which(substr(Bbog[,2],1,6)=="SS-BOG"), c(2,7,8)]

#identifying the quadrats
bog$quadrat <- substr(bog$id,1,15)

#Graph 1frequency of occurrence quadrat graph
freq <- sort(table(bog$species)) / 7 * 100
freq

#assinging colors green = bog indicator, orangey = Rhodo, grey = other
cols <- rep("#238443", length(freq))
cols[which(names(freq)=="Rhododendron")] <- "#E69F00"
cols[which(names(freq) %in% c("Purple Moor Grass","Blackberry"))] <- "grey70"
cols[which(substr(names(freq),1,5)=="Devil")] <- "grey70"

par(mar=c(5,12,3,1))
barplot(freq, horiz=TRUE, las=1, col=cols, xlab="% of Quadrats", main="Frequency of Occurrence")
legend("bottomright", legend=c("Bog indicator","Invasive non-native","Other"),
       fill=c("#238443","#E69F00","grey70"), cex=0.5)

#cleaning up data for use eventID is only written on the first row of each site, so fill it down
Bbog <- fill(Bbog, eventID)

#filtering for only bog sites
bog <- filter(Bbog, str_detect(eventID, "SS-INV-PD"))
bog$individualCount <- as.numeric(bog$individualCount)

#renaming IDs to site 1-9
bog$Site <- paste("Site", match(bog$eventID, unique(bog$eventID)))

#graph 2 benthic invertebrates per sample site 
ggplot(bog, aes(x = Site, y = individualCount, fill = commonName)) +
  geom_col() +
  scale_fill_manual(values = c("#E69F00", "#56B4E9", "#009E73", "#F0E442",
                               "#0072B2", "#D55E00", "#CC79A7")) +
  labs(title = "Benthic Invertebrates in the Bog Sample Sites",
       x = "Sample site",
       y = "Number of individuals",
       fill = "Invertebrate") +
  theme_classic()


#aquatic invertebrates
#Keep the invertebrate rows  that have a taxon name
inv <- Bbog[which(substr(Bbog$occurrenceID,4,6)=="INV" & !is.na(Bbog$commonName)),]
inv$n <- as.numeric(inv$individualCount)
inv <- inv[which(inv$n > 0),]

#Habitat naming
inv$habitat <- "Bog"
inv$habitat[which(substr(inv$occurrenceID,1,2)=="NS")] <- "North stream"

#Graph 3 total individuals of each taxon in each habitat
inv.tab <- xtabs(n ~ commonName + habitat, data=inv)
inv.tab <- inv.tab[order(rowSums(inv.tab)),]    
inv.tab

par(mar=c(5,9,3,1))
barplot(t(inv.tab), horiz=TRUE, las=1, col=c("#009E73","#56B4E9"),
        legend.text=TRUE, args.legend=list(x="bottomright", cex=0.6),
        xlab="Total individuals", main="Invertebrate Abundance by Taxon and Habitat")
