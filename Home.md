Welcome to the Video-Game-Sales-Project-in-R wiki!

# load csv file
library(readr)
library(dplyr)
library(ggplot2)


#video games will be the variable to read the excel file of video game sales
videogames <- read_csv("vgsales.csv")

#the videogames variable will allow the excel sheet to run on the console
videogames

#alternate way to view the video games excel file
View(videogames)

videogames$Publisher
videogames$Year
videogames$Genre
videogames$NA_Sales
videogames$EU_Sales
videogames$JP_Sales

hist(videogames$NA_Sales)
z = log(videogames$NA_Sales)
hist(z, col = "red", xlab = "NA_Sales", main = "Histogram")
barplot(table(videogames$NA_Sales), main = "NA_Sales", ylab = "Number of People", xlab = "Percentage of Sales")

hist(videogames$EU_Sales)
y = log(videogames$EU_Sales)
hist(y, col = "yellow", xlab = "EU_Sales", main = "Histogram")
barplot(table(videogames$EU_Sales), main = "EU_Sales", ylab = "Number of People", xlab = "Percentage of Sales")

#The graph is left skewed so we need to take the logarithm to fix the histogram
hist(videogames$Global_Sales)

#We take the log of the previous histogram to make the new one in order to find the actual data
w = log(videogames$Global_Sales)

#This Histogram shows me how Global Sales took place while looking at its frequency
hist(w, col = "blue", xlab = "Global_Sales", main = "Histogram")

barplot(table(videogames$Global_Sales), main = "Global_Sales", ylab = "Number of People", xlab = "Percentage of Sales")

hist(videogames$JP_Sales)
v = log(videogames$JP_Sales)
hist(v, xlab =" JP_Sales", main = "Histogram")
barplot(table(videogames$Other_Sales), main = "Global_Sales", ylab = "Number of People", xlab = "Percentage of Sales")

#After looking at the log of each Histogram I can infeere that the Histograms of the 4 different sales are close to the normal distribution."

pc <- c("PC")
xbox <- c("X360", "XB", "XOne")
nintendo <- c("Wii", "WiiU", "N64", "GC", "NES", "3DS", "DS") 
playstation <- c("PS", "PS2", "PS3", "PS4", "PSP", "PSV")

mean(videogames$NA_Sales)
median(videogames$NA_Sales)
var(videogames$NA_Sales)
sd(videogames$NA_Sales)

mean(videogames$EU_Sales)
median(videogames$EU_Sales)
var(videogames$EU_Sales)
sd(videogames$EU_Sales)

#Comparing the mean, median, variance and standard deviation of video game sales
#between North America and Europe, North America has a greater mean, median,
#variance and standard deviation
#This let's me to infer that video game sales are higher in North America by 
#every console compared to Euopre or even that North America may have a higher
#population of video game sales compared to Europe

mean(videogames$Global_Sales)
median(videogames$Global_Sales)
var(videogames$Global_Sales)
sd(videogames$Global_Sales)

#I decided I wanted to check the mean, median, variance and standard deviation of
#global video game sales to check the sales is entirely nationally

#grouping x-axis labels to attempt to make a graph for comparison
pc <- c("PC")
xbox <- c("X360", "XB", "XOne")
nintendo <- c("Wii", "WiiU", "N64", "GC", "NES", "3DS", "DS") 
playstation <- c("PS", "PS2", "PS3", "PS4", "PSP", "PSV")

boxplot(videogames$NA_Sales)
boxplot(videogames$EU_Sales)
boxplot(videogames$JP_Sales)
boxplot(videogames$Global_Sales)

#I will check the minimum and maximum of video game sales between NA, EU and JP to see the differences in percentages of sales
min(videogames$NA_Sales)
max(videogames$NA_Sales)

min(videogames$EU_Sales)
max(videogames$EU_Sales)

min(videogames$JP_Sales)
max(videogames$JP_Sales)

#We can conclude that North America has a maximum amount of video game sales compared to Europe and Japan 

#I have taken the log of these variables because when I do any graph I can conclude that none of the variables are normally distributed so this will help figure out what are the variables normal distribution

#try to change variables on this graph
NA.Sales.Log <- log(videogames$NA_Sales)
EU.Sales.Log <- log(videogames$EU_Sales)
JP.Sales.Log <- log(videogames$JP_Sales)
Other.Sales.Log <- log(videogames$Other_Sales)
Global.Sales.Log <- log(videogames$Global_Sales)

videogames.log <- cbind.data.frame(NA.Sales.Log, EU.Sales.Log, JP.Sales.Log, Other.Sales.Log,Global.Sales.Log)
videogames <- cbind.data.frame(videogames, videogames.log)

#check to see what these functions do after the mutate variable
#this allows me to combine each different kinds of consoles into one console
#through this I can then put each console into one platform to see which console has done the best in sales
pc <- c("PC")
xbox <- c("X360", "XB", "XOne")
nintendo <- c("Wii", "WiiU", "N64", "GC", "NES", "3DS", "DS") 
playstation <- c("PS", "PS2", "PS3", "PS4", "PSP", "PSV")
videogames <- videogames %>%
  mutate(Platform.type = ifelse(Platform %in% pc, "PC",
                                ifelse(Platform %in% xbox, "Xbox",
                                       ifelse(Platform %in% nintendo, "Nintendo", 
                                              ifelse(Platform %in% playstation, "Playstation", "Others"))))) 

ggplot(videogames, aes(x = Platform.type)) + geom_bar(fill = "blue")
#This bar plot illustrates how each console does on videogame sales
#We can conclude that playstation has the most set of sales with Ninetendo coming in 2nd place and Xbox coming in 3rd place
#This is a bar graph that shows all sales added together from NA, EU, JP, GS and OS

plot(videogames$Global_Sales, main = 'Total Number of Sales Globally',
     xlab = 'Number of Sales per person',
     ylab = 'Number of Sales per country')

plot(videogames$Global_Sales, main = 'Total Number of Sales Globally',
     xlab = 'Number of Sales per person',
     ylab = 'Number of Sales per country')
#This Scatter plot tells me that certain games were not sold at the Global level because of laws on Video Game bans which is why some video game bans are 0

plot(videogames$NA_Sales, main = 'Total Number of Sales in North America',
     xlab = 'Number of Sales per person',
     ylab = 'Number of Sales per State')
plot(videogames$JP_Sales, main = 'Total Number of Sales in Japan',
     xlab = 'Number of Sales per person',
     ylab = 'Number of Sales per State')

#Comparing the data between North American Sales and Japan Sales shows me that their Sales focus more on games they make in the country rather than independent games 
plot(videogames$NA_Sales, main = 'Total Number of Sales in North America',
     xlab = 'Number of Sales per person',
     ylab = 'Number of Sales per State')
abline(lm(videogames$NA_Sales ~ videogames$JP_Sales))
t.test(videogames$NA_Sales)
CI(df$videogames, ci =.95)