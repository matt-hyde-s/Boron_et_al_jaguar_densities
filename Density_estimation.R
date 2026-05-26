# Boron et al density script

#R script and full results for jaguar density analysis 

library("secr")


capthist<-read.capthist("CaptureHistoryAurora24.txt","TrapInfoAurora24.txt", 
                        detector="proximity", fmt="trapID",covnames="Sex",noccasions=80,skip=1)


summary(capthist)
plot(capthist,border=2000,tracks=FALSE,varycol=TRUE)

RPSV(capthist, CC = FALSE)

buffer=13000

MMDM(capthist, min.recapt = 1, full = FALSE, userdist = NULL, mask = NULL)

buffer=13000


secr.sex<- secr.fit (capthist ,model = list(g0~h2,sigma~h2,D~1), trace=FALSE, buffer=buffer, detectfn = 'HN')

secr.sex

secr.fit(capthist = capthist, model = list(g0 ~ h2, sigma ~ h2, 
                                           D ~ 1), buffer = buffer, trace = FALSE)

secr.sex.s<- secr.fit (capthist ,model = list(g0~1,sigma~h2), trace=FALSE, buffer=buffer, detectfn = 'HN')

secr.sex.s

secr.fit(capthist = capthist, model = list(g0 ~ 1, sigma ~ h2), 
         buffer = buffer, trace = FALSE)


secr.sex.g0<- secr.fit (capthist ,model = list(g0~h2,sigma~1), trace=FALSE, buffer=buffer, detectfn = 'HN')

secr.sex.g0

secr.fit(capthist = capthist, model = list(g0 ~ h2, sigma ~ 1), 
         buffer = buffer, trace = FALSE)



secr.0<- secr.fit (capthist ,model = list(g0~1,sigma~1), trace=FALSE, buffer=buffer, detectfn = 'HN')



secr.fit(capthist = capthist, model = list(g0 ~ 1, sigma ~ 1), 
         buffer = buffer, trace = FALSE)


AIC(secr.0,secr.sex,secr.sex.g0,secr.sex.s) 
