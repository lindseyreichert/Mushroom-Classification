library(rpart) #building decision tree
library(rpart.plot) #plotting decision tree
library(caret) #splits data
library(e1071) #confusion matrix
mushrooms <- read.csv("/Users/lindseyreichert/Downloads/mushrooms.csv", stringsAsFactors=FALSE++++) 
set.seed(12345)
unique(mushrooms$class)
summary(mushrooms)
# Convert all columns to factors and assign readable labels
mushrooms$class <- factor(mushrooms$class, levels = c("e", "p"), labels = c("Edible", "Poisonous"))
mushrooms$cap.shape <- factor(mushrooms$cap.shape, 
                         levels = c("b", "c", "x", "f", "k", "s"), 
                         labels = c("bell", "conical", "convex", "flat", "knobbed", "sunken"))
mushrooms$cap.surface <- factor(mushrooms$cap.surface, 
                           levels = c("f", "g", "y", "s"), 
                           labels = c("fibrous", "grooves", "scaly", "smooth"))
mushrooms$cap.color <- factor(mushrooms$cap.color, 
                         levels = c("n", "b", "c", "g", "r", "p", "u", "e", "w", "y"), 
                         labels = c("brown", "buff", "cinnamon", "gray", "green", 
                                    "pink", "purple", "red", "white", "yellow"))
mushrooms$bruises <- factor(mushrooms$bruises, levels = c("t", "f"), labels = c("bruises", "no"))
mushrooms$odor <- factor(mushrooms$odor, 
                    levels = c("a", "l", "c", "y", "f", "m", "n", "p", "s"), 
                    labels = c("almond", "anise", "creosote", "fishy", "foul", 
                               "musty", "none", "pungent", "spicy"))
mushroomsgill.attachment <- factor(mushrooms$gill.attachment, levels = c("a", "d", "f", "n"), 
                               labels = c("attached", "descending", "free", "notched"))
mushrooms$gill.spacing <- factor(mushrooms$gill.spacing, levels = c("c", "w", "d"), 
                            labels = c("close", "crowded", "distant"))
mushrooms$gill.size <- factor(mushrooms$gill.size, levels = c("b", "n"), labels = c("broad", "narrow"))
mushrooms$gill.color <- factor(mushrooms$gill.color, 
                          levels = c("k", "n", "b", "h", "g", "r", "o", "p", 
                                     "u", "e", "w", "y"), 
                          labels = c("black", "brown", "buff", "chocolate", 
                                     "gray", "green", "orange", "pink", 
                                     "purple", "red", "white", "yellow"))
mushrooms$stalk.shape <- factor(mushrooms$stalk.shape, levels = c("e", "t"), 
                           labels = c("enlarging", "tapering"))
mushrooms$stalk.root <- factor(mushrooms$stalk.root, levels = c("b", "c", "u", "e", "?"), 
                          labels = c("bulbous", "club", "cup", "equal", "missing"))
mushrooms$stalk.surface.above.ring <- factor(mushrooms$stalk.surface.above.ring, 
                                        levels = c("f", "y", "k", "s"), 
                                        labels = c("fibrous", "scaly", "silky", "smooth"))
mushrooms$stalk.surface.below.ring <- factor(mushrooms$stalk.surface.below.ring, 
                                        levels = c("f", "y", "k", "s"), 
                                        labels = c("fibrous", "scaly", "silky", "smooth"))
mushrooms$stalk.color.above.ring <- factor(mushrooms$stalk.color.above.ring, 
                                      levels = c("n", "b", "c", "g", "o", "p", 
                                                 "e", "w", "y"), 
                                      labels = c("brown", "buff", "cinnamon", "gray", 
                                                 "orange", "pink", "red", "white", "yellow"))
mushrooms$stalk.color.below.ring <- factor(mushrooms$stalk.color.below.ring, 
                                      levels = c("n", "b", "c", "g", "o", "p", 
                                                 "e", "w", "y"), 
                                      labels = c("brown", "buff", "cinnamon", "gray", 
                                                 "orange", "pink", "red", "white", "yellow"))
mushrooms$veil.type <- factor(mushrooms$veil.type, levels = c("p", "u"),  labels = c("partial", "universal"))
mushrooms$veil.color <- factor(mushrooms$veil.color, levels = c("n", "o", "w", "y"), 
                          labels = c("brown", "orange", "white", "yellow"))
mushrooms$ring.number <- factor(mushrooms$ring.number, levels = c("n", "o", "t"), 
                           labels = c("none", "one", "two"))
mushrooms$ring.type <- factor(mushrooms$ring.type, 
                         levels = c("c", "e", "f", "l", "n", "p", "s", "z"), 
                         labels = c("cobwebby", "evanescent", "flaring", "large", "none", "pendant", "sheathing", "zone"))
mushrooms$spore.print.color <- factor(mushrooms$spore.print.color, 
                                 levels = c("k", "n", "b", "h", "r", "o", "u", "w", "y"), 
                                 labels = c("black", "brown", "buff", "chocolate", "green", "orange", "purple", "white", "yellow"))
mushrooms$population <- factor(mushrooms$population, 
                          levels = c("a", "c", "n", "s", "v", "y"), 
                          labels = c("abundant", "clustered", "numerous", "scattered", "several", "solitary"))
mushrooms$habitat <- factor(mushrooms$habitat, 
                       levels = c("g", "l", "m", "p", "u", "w", "d"), 
                       labels = c("grasses", "leaves", "meadows", "paths","urban", "waste", "woods"))
set.seed(12345)
trainIndex<-createDataPartition(mushrooms$class,p=.8,list=FALSE) 
trainData<-mushrooms[trainIndex,] 
testData<-mushrooms[-trainIndex,]
treeModel<-rpart(class~.,data=trainData,method="class")
print(treeModel)
rpart.plot(treeModel)#prediction tree
predictions<-predict(treeModel,newdata=testData,type="class")
confMatrix<-confusionMatrix(predictions,testData$class)
print(confMatrix) #confusion matrix

