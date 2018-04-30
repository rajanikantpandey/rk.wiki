Welcome to the rk wiki!


library(twitteR)
library(RCurl)

consumer_key = 'm8wTqijzGjyAw1G6ZSw3oH7Bi'
consumer_secret = '7Rs6mfXRK0o7xnUiU0CxN2hfqWpaN21GYpmTMNwKVoEgzM2Dun'
access_token = '3171918590-JYUfeqqnTGodgKpRuGqZTI2sEdQrRtXoZbCQ2Qh'
access_secret = 'FbTjwYjXvyecURkicHIeiJRa8VGFynbYiFLTGgWxkHzkc'

setup_twitter_oauth(consumer_key, consumer_secret, access_token, access_secret)
########

modi.tweets = searchTwitter("Modi+GST", 20, resultType="recent", lang="en")
modi.tweets

# str(modi.tweets)
class(modi.tweets)

modi.text = sapply(modi.tweets, function(x) x$getText())
modi.text

# need to strip all urls...
# they always occur at the end of a tweet (?), so easy to strip...
modi.text = gsub('http.*', '', modi.text)
modi.text

class(modi.text)
str(modi.text)

# convert to corpus

library(tm)
modi.corpus = Corpus(VectorSource(modi.text))

modi.corpus

# to see a tweet
writeLines(as.character(modi.corpus[7]))
#

modi.corpus = tm_map(modi.corpus, removePunctuation)
modi.corpus = tm_map(modi.corpus, removeNumbers)
modi.corpus = tm_map(modi.corpus, content_transformer(tolower))
modi.corpus = tm_map(modi.corpus, removeWords, stopwords("english")) 
modi.corpus = tm_map(modi.corpus, removeWords, c("modi", "gst"))

library(wordcloud)

wordcloud(modi.corpus)

########################################################


modi.dtm = DocumentTermMatrix(modi.corpus)
nrow(modi.dtm)	#500
ncol(modi.dtm)	#1187

inspect(modi.dtm[5:10, 70:76])

# frequencies
findFreqTerms(modi.dtm, 5)

# to get individual term frequencies
dtm2 = as.matrix(modi.dtm)
freq = colSums(dtm2)
freq = sort(freq, decreasing=T)
head(freq)
freq["congress"]
freq["cpi"]

#########################################################

# IGNORE...
modi.df = as.data.frame(inspect(modi.dtm))
write.csv(modi.df, "modi-gst.csv")

#??
modi.dtm.sparse = removeSparseTerms(modi.dtm, 0.99)
ncol(modi.dtm)
# END IGNORE

#########################################################

# make a TDM

modi.tdm = TermDocumentMatrix(modi.corpus)
dim(modi.tdm)
tdmatrix = as.matrix(modi.tdm)
tdmatrix[tdmatrix>=1] = 1

# convert to a term-term adjacency matrix
termMatrix = tdmatrix %*% t(tdmatrix) 

# inspect some terms
termMatrix[5:10, 5:10]

library(igraph)

g = graph.adjacency(termMatrix, weighted=T, mode="undirected")
g = simplify(g)
plot(g)

tkplot(g, layout=layout.kamada.kawai, vertex.color="red")
