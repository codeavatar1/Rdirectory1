
e <-globalenv()
#e.prod <-0
if (!e.prod) wd <-getwd()
if (e.prod) wd <-"C:\\Users\\bvh89\\OneDrive\\Documents\\directory1"

e$scriptDir <- paste(wd, "\\", sep = "")

e$dirName <- e$scriptDir
e$prodDir <- e$scriptDir
e$analyticsLog <- 'C:\\Users\\bvh8924\\eclipse-workspace\\apache-tomcat-9.0.24\\logs\\analytics.log'


#set working dir
e$workDir <- 'C:\\Users\\bvh89\\Documents\\'
e$tradestationOutDir <- "C:\\Users\\bvh89\\OneDrive\\Apps\\tradestation\\"
e$dataDir <- paste(wd, "//data//", sep ="")
e$datanoIndsDir <- paste(wd,"//datanoinds/", sep ="")
e$onedriveDir <- "C:\\Users\\bvh89\\OneDrive\\Apps\\"
e$workingDir <- e$workDir
myenv <- e
myList <- list()
myenv$myList <- myList

#set working dir
myenv$workDir <- 'C:\\Users\\bvh89\\OneDrive\\apps\\tradestation'
myenv$processFile <- ""
myenv$processDir <- 'C:\\Users\\bvh89\\OneDrive\\apps'
myenv$trigDir <- 'C:\\Users\\bvh89\\OneDrive\\Documents'
myenv$trigFile <- 'TriggerOut.txt'
myenv$trigFile <- "C:\\Users\\bvh89\\OneDrive\\Documents\\TriggerOut.txt"
print(myenv)

