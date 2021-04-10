install.packages("topicmodels")
install.packages("stm")
install.packages("ldatuning")
install.packages("LDAvis")
library(tidyverse)
library(tidytext)
library(SnowballC)
library(topicmodels)
library(stm)
library(ldatuning)
library(knitr)
library(LDAvis)

ts_forum_data <-read_csv("D:/From Desktop/LELA/ECI 588 Data mining in Education by Shuan Kellogg/Projects/Data/Unit3 Topic modeling/ts_forum_data.csv",
          col_types=cols(course_id=col_character(),
                 forum_id=col_character(),
                 discussion_id=col_character(),
                 post_id=col_character())
          )

list(ts_forum_data)

r2ndtry<-read.csv("https://github.com/sbkellogg/eci-588/tree/main/unit-3/data")

forums_tidy<-ts_forum_data %>%
  unnest_tokens(outpu=word,input=post_content) %>%
  anti_join(stop_words, by= "word")

view(forums_tidy)

forums_tidy %>%
  count(word,sort=TRUE)

forums_tidy %>%
  filter(word=="time" | word=="agree", sort=TRUE) %>%
  filter(grepl("agree", word)) %>%
  sample_n(10) %>%
  view()
#using "grepl" to function as a matching tool
#these functions share in common as in select and match based on certain rules

ts_forum_data %>%
  filter(grepl('activity*', post_content))%>%
  select(post_content) %>%
  sample_n(10) 
##select the variable post_content and show any rows that contains "activity"

forums_dtm <- forums_tidy %>%
  count(post_id, word) %>%
  cast_dtm(post_id, word, n)

temp <- textProcessor(ts_forum_data$post_content,
                      metadata = ts_forum_data,
                      lowercase=TRUE,
                      removestopwords=TRUE,
                      removenumbers=TRUE,
                      removepunctuation=TRUE,
                      wordLengths=c(3,Inf),
                      stem=TRUE,
                      onlycharacter= FALSE,
                      striphtml=TRUE,
                      customstopwords=NULL)
##class is character,5761 docs, 13666 documents, I don't see "sparsity" in this case.
meta <- temp$meta
vocab <- temp$vocab
docs <- temp$documents

stemmed_forums <- ts_forum_data %>%
  unnest_tokens(output = word, input = post_content) %>%
  anti_join(stop_words, by = "word") %>%
  mutate(stem = wordStem(word))

stemmed_forums

count(stemmed_forums,stem)
##by using count, we can see there are 10,060 stems compared to 165,720 words, which greatly reduced columns by 155,660.  
##yes, using stem did increase the sparsity since similar words were considered the same word and thus increased its count.

stemmed_dtm <- ts_forum_data %>%
  unnest_tokens(output = word, input = post_content) %>%
  anti_join(stop_words, by = "word") %>%
  mutate(stem = wordStem(word)) %>%
  count(stem)

stemmed_dtm

n_distinct(ts_forum_data$forum_name)

forums_lda<-LDA(forums_dtm,k=20,control=list (seed=588))
forums_lda
## A LDA_VEM topic model with 20 topics.588 is a random number that is used to makes sure it turns out to be the same result everytime.

docs <- temp$documents
meta <- temp$meta
vocab <- temp$vocab

forums_stm <- stm(documents=docs,data=meta,vocab=vocab,
                  prevalence =~ course_id + forum_id,
                  K=20,
                  max.em.its=25,
                  verbose = FALSE)
forums_stm

par("mar")
par(mar=c(1,1,1,1))
##before plot argument, par arguments are used here to avoid "error in plot.new() : figure margins too large"
plot.STM(forums_stm,n=5)

forums_stm1 <- stm(documents=docs,data=meta,vocab=vocab,
                   prevalence =~ course_id + forum_id,
                   K=15,
                   max.em.its=15,
                   verbose = FALSE)
forums_stm1
forums_stm2 <- stm(documents=docs,data=meta,vocab=vocab,
                  prevalence =~ course_id + forum_id,
                  K=25,
                  max.em.its=25,
                  verbose = FALSE)
forums_stm2
##change the number of k, and see which one seems to be closer to the results of k=20? 

par("mar")
par(mar=c(1,1,1,1))
##before plot argument, par arguments are used here to avoid "error in plot.new() : figure margins too large"
plot.STM(forums_stm2,n=5)

k_metrics<-FindTopicsNumber(
  forums_dtm, topics=seq(10,75,by=5),
  metrics = "Griffiths2004", method="Gibbs", 
  control=list(),mc.cores=NA,return_models = FALSE,
  verbose=FALSE, libpath=NULL)
FindTopicsNumber_plot(k_metrics)

findingk<-searchK(docs,vocab,K=c(5:15), 
                  data=meta, verbose=FALSE)
plot(findingk)
##according to the walkthru,this process will run for a whole night. I'm wondering where can I see its "running" status.

terms(forums_lda, 5)
tidy_lda<-tidy(forums_lda)
tidy_lda

top_terms <- tidy_lda %>%
  group_by(topic) %>%
  slice_max(beta, n = 5, with_ties = FALSE) %>%
  ungroup() %>%
  arrange(topic, -beta)
top_terms %>%
  mutate(term = reorder_within(term, beta, topic)) %>%
  group_by(topic, term) %>%
  arrange(desc(beta)) %>%
  ungroup() %>%
  ggplot(aes(beta, term, fill = as.factor(topic))) +
  geom_col(show.legend = FALSE) +
  scale_y_reordered() +
  labs(title = "Top 5 terms in each LDA topic",
       x = expression(beta), y = NULL) +
  facet_wrap(~ topic, ncol = 4, scales = "free")

td_beta <- tidy(forums_lda)
td_gamma <- tidy(forums_lda, matrix = "gamma")
td_beta

top_terms<-td_beta %>%
  arrange(beta) %>%
  group_by(topic) %>%
  top_n(7,beta) %>%
  arrange(-beta) %>%
  select(topic,term) %>%
  summarise(terms=list(term)) %>%
  mutate(terms=map(terms,paste,collapse=",")) %>%
  unnest

gamma_terms <- td_gamma %>%
  group_by(topic) %>%
  summarise(gamma = mean(gamma)) %>%
  arrange(desc(gamma)) %>%
  left_join(top_terms, by = "topic") %>%
  mutate(topic = paste0("Topic ", topic),
         topic = reorder(topic, gamma))
gamma_terms %>%
  select(topic, gamma, terms) %>%
  kable(digits = 3,
        col.names = c("Topic", "Expected topic proportion", "Top 7 terms"))
  
plot(forums_stm, n = 7)

ts_forum_data_reduced <-ts_forum_data$post_content[-temp$docs.removed]
findThoughts(forums_stm,
             texts = ts_forum_data_reduced,
             topics = 2, n = 10, thresh = 0.5)

findThoughts(forums_stm,
             texts = ts_forum_data_reduced,
             topics = 16, n = 10, thresh = 0.5)

findThoughts(forums_stm,
             texts = ts_forum_data_reduced,
             topics = 3, n = 10, thresh = 0.5)