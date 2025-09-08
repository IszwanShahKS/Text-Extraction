#####################################
########## Part 1: Task 3 ###########
#####################################

#####======#####
#1. Load library
#####======#####

library(tm)
library(wordcloud2)
library(SnowballC)
library(textstem)
library(ggplot2)

#####=====================#####
#2. Load dataset from directory
#####=====================#####

lyric <- VCorpus(DirSource("lyrics"))
inspect(lyric)

#####=========####
#3. Pre-processing
#####=========####

#(i) Change to lower case

lyric.1 <- tm_map(lyric, content_transformer(tolower))
inspect(lyric.1)
sapply(lyric.1, as.character)

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~#

#(ii) Change any character into space

toSpace <- content_transformer(function(x, pattern){
  return(gsub(pattern, " ", x))
})

#(ii)(a) Remove hyphen (-)

lyric.2 <- tm_map(lyric.1, toSpace, "-")
inspect(lyric.2)
sapply(lyric.2, as.character)

#xxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxx#

#(ii)(b) Remove specific words

# Words to remove

words.remove <- c("ooh", "woo", "yeah", "oh",
                  "ah", "hey", "hoo", "doo",
                  "ie", "eh", "ya", "what about us",
                  "what about it", "whoa")

# Using For loop to remove these words

for (word in words.remove) {
  lyric.2 <- tm_map(lyric.2, toSpace, paste0("\\b", word, "\\b"))
}

inspect(lyric.2)
sapply(lyric.2, as.character)

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~#

#(iii) Remove numbers

lyric.3 <- tm_map(lyric.2, removeNumbers)
inspect(lyric.3)
sapply(lyric.3, as.character)

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~#

#(iv) Remove punctuation

lyric.4 <- tm_map(lyric.3, removePunctuation)
inspect(lyric.4)
sapply(lyric.4, as.character)

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~#

#(v) Remove stopwords

lyric.5 <- tm_map(lyric.4, removeWords, stopwords("en"))
inspect(lyric.5)
sapply(lyric.5, as.character)

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~#

#(vi) Remove whitespace

lyric.6 <- tm_map(lyric.5, stripWhitespace)
inspect(lyric.6)
sapply(lyric.6, as.character)

#####========####
#4. Lemmatization
#####========####

lyric.lemm <- tm_map(lyric.6, content_transformer(lemmatize_strings))
inspect(lyric.lemm)
sapply(lyric.lemm, as.character)

#####=================================================####
#5. Document Term Matrix (DTM), Tabulate terms & frequency
#####=================================================####

#(i) Term Document Matrix

lyric.dtm <- DocumentTermMatrix(lyric.lemm,
                                control=list(wordLengths=c(2,20),
                                           bounds=list(global=c(2,100))))

lyric.freq <- colSums(as.matrix(lyric.dtm))

table(lyric.freq)
#indicate how many times those term appears across all documents
# 2 3 4 (frequency)
# 7 8 9 (no. of term)


length(lyric.freq) #47

ord.lyric<-order(lyric.freq, decreasing=T)
# order of term begin with the highest frequency appears across all documents

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~#

#(ii) Create Frequency data frame

lyric.freq.df <- data.frame(names(lyric.freq), lyric.freq)

# rename columns
names(lyric.freq.df)<-c("Term","Freq")

# Sort by frequency descending
lyric.freq.df <- lyric.freq.df[order(-lyric.freq.df$Freq), ]

# Maintain data set with frequency at least 5 times
lyric.freq.df1 <- subset(lyric.freq.df, Freq >= 5)

# Maintain data set with top 10 terms
lyric.freq.df2 <- lyric.freq.df[1:10, ]

#####========####
#6. Visualization
#####========####

# frequency at least 5
set.seed(123)
wordcloud2(lyric.freq.df1, size=0.75, shape = "star", 
           color="random-light", backgroundColor="brown",
           minRotation = pi/6, maxRotation = pi/6, rotateRatio = 1.5)

# top10 terms
set.seed(123)
wordcloud2(lyric.freq.df2, size=0.7, shape = "triangle", 
           color="random-light", backgroundColor="darkblue")
