---
title: "Key Topics on PBL on Twitter"
author: "Lili Wang"
date: "4/29/2021"
output: ioslides_presentation
---

```{r setup, include=FALSE}
knitr::opts_chunk$set(echo = FALSE)
```
```{r echo=FALSE, message=FALSE, warning=FALSE}
library(writexl)
library(rtweet)
library(readr)
library(readxl)
library(dplyr)
library(tidyverse)
library(tidytext)
library(ggplot2)
library(tweenr)
library(wordcloud2)
library(dataedu)
library(here)
library(SnowballC)
library(topicmodels)
library(stm)
library(ldatuning)
library(knitr)
library(LDAvis)

pbl_tweets<-read_csv("c:/Users/Vicky/Documents/data/pbl_tweets_1.csv", 
                     col_types = 
              cols(status_id=col_character(),user_id=               col_character())
                     )

pbl_tweets<-filter(pbl_tweets,lang=="en")
pbl_text<-select(pbl_tweets,status_id,screen_name,user_id, source, created_at,text)
pbl_data<-pbl_text

tweets_tidy<-pbl_data %>%
  unnest_tokens(output = word,input= text) %>%
  anti_join(stop_words, by= "word") %>%
  filter(!grepl("pbl",word)) %>%
  filter(!grepl("project", word)) %>%
  filter(!grepl("amp", word)) %>%
  filter(!grepl("project",word)) %>%
  filter(!grepl("learning",word)) %>%
  filter(!grepl("https",word)) %>%
  filter(!grepl("t.co",word)) %>%
  filter(!grepl("pblchat",word)) %>%
  filter(!grepl("based",word))
```
## Questions
What topics do people talk about in terms of project-based learning (PBL) on Twitter?
 
## Methods
**Data Source**: The recent 200 tweets that are related to PBL on Twitter using Twitter API.
(Reduced number of tweets from 5,000 to 200 due to the limited memory)


**Data Processing**: Tokenized, stemming, tidied text, and Latent Dirichlet allocation (LDA).


**Data Analysis**: Word Counts, Term Frequency, Document-topic Probabilities, Griffiths2004 Metrics

# Findings

## Words Used to Describe PBL
```{r echo=FALSE, warning=FALSE}
wordcloud_count<-tweets_tidy %>%
  count(word,sort=T) %>%
  filter(n>=15) %>%
  select(word,n)
wordcloud2(wordcloud_count)
```

## Quotes Used to Describe PBL with "stem" or "world"
```{r message=FALSE, warning=FALSE, include=FALSE}
tweets_quotes <- pbl_data %>%
  filter(grepl("stem|world", text)) %>%
  sample_n(10)
```
- Join us next Saturday the 24th on the discussion of Project Based Learning in Space and the future of education. https://t.co/vnFHonZTWN #edtech #stem 
- Do your students ever ask you: "When am I ever going to need this?"If they do, consider rigorous PBL units in middle and high school math as your answer to that age-old student question.#stem #msch… https://t.co/AYPAbl2rJV
- What is Project Based Learning? Project Based Learning (PBL) is a teaching method in which students learn by actively engaging in real-world and personally meaningful projects. Learn more here! https://t.co/w0S1cWsKJG
- The world has so much to offer, and we can use it to help empower our students! Let's think about our daily living experiences and bring it to the classroom by implementing project based learning approaches. Think about the quality of education our students will receive! #pblworld 

## Number of Topics using Metrics "Griffiths2004"
```{r message=FALSE, warning=FALSE, include=FALSE}
tweets_dtm <- tweets_tidy %>%
  count(user_id, word) %>%
  cast_dtm(user_id, word, n)

temp <- textProcessor(pbl_data$text,
                      metadata = pbl_data,
                      lowercase=TRUE,
                      removestopwords=TRUE,
                      removenumbers=TRUE,
                      removepunctuation=TRUE,
                      wordLengths=c(3,Inf),
                      stem=TRUE,
                      onlycharacter= FALSE,
                      striphtml=TRUE,
                      customstopwords=NULL)

meta<-temp$meta
vocab<-temp$vocab
docs<-temp$documents

stemmed_tweets <- pbl_data %>%
  unnest_tokens(output = word, input = text) %>%
  anti_join(stop_words, by = "word") %>%
  mutate(stem = wordStem(word))
n_distinct(pbl_data$source)
k_metrics <- FindTopicsNumber(
  tweets_dtm,
  topics = seq(10, 75, by = 5),
  metrics = "Griffiths2004",
  method = "Gibbs",
  control = list(),
  mc.cores = NA,
  return_models = FALSE,
  verbose = FALSE,
  libpath = NULL)
```
```{r}
FindTopicsNumber_plot(k_metrics)
```

## Top 5 Terms in Each STM Topic 
```{r message=FALSE, warning=FALSE, include=FALSE}
tweets_lda <- LDA(tweets_dtm,
                  k = 14,
                  control = list(seed = 588))
tweets_stm <- stm(documents=docs,
                  data=meta,
                  vocab=vocab, 
                  prevalence =~ user_id + status_id,
                  K=14,
                  max.em.its=5,
                  verbose = FALSE)
```
```{r}
plot.STM(tweets_stm,n=5)
```

## Interactive Graph of Intertopic Distance Map and It's 30 Most Salient Terms
```{r message=FALSE, warning=FALSE, include=FALSE}
toLDAvis(mod = tweets_stm, docs = docs)
terms(tweets_lda, 5)
tidy_lda <- tidy(tweets_lda)
top_terms <- tidy_lda %>%
  group_by(topic) %>%
  slice_max(beta, n = 5, with_ties = FALSE) %>%
  ungroup() %>%
  arrange(topic, -beta)
```
**Click here** http://localhost:10136/session/fileeb4812945831/index.html#topic=0&lambda=1&term=


## Top 5 Terms in Each LDA Topic
```{r message=FALSE, warning=FALSE}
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
```

## Top 7 Terms in Each Gamma Topic
```{r message=FALSE, warning=FALSE, include=FALSE}
td_beta <- tidy(tweets_lda)
td_gamma <- tidy(tweets_lda, matrix = "gamma")

top_terms <- td_beta %>%
  arrange(beta) %>%
  group_by(topic) %>%
  top_n(7, beta) %>%
  arrange(-beta) %>%
  select(topic, term) %>%
  summarise(terms = list(term)) %>%
  mutate(terms = map(terms, paste, collapse = ", ")) %>%
  unnest()

gamma_terms <- td_gamma %>%
  group_by(topic) %>%
  summarise(gamma = mean(gamma)) %>%
  arrange(desc(gamma)) %>%
  left_join(top_terms, by = "topic") %>%
  dplyr::mutate(topic = paste0("Topic ", topic),
         topic = reorder(topic, gamma))

gamma_terms %>%
  select(topic, gamma, terms) %>%
  kable(digits = 3,
        col.names = c("Topic", "Expected topic proportion", "Top 7 terms"))
```
```{r}
plot(tweets_stm, n = 7)
```

## Conclusion
By comparing and contrasting the extracted topics using the stm, lda, and gamma function, following themes seem to emerge:
1. **What PBL is about and can bring about** Project-based learning is a pedagogy endeavors to cultivating deep learning through projects. For example, terms such as "question," "opportunities," "share," and "inquiry" in Topics 1, 2, 9 in LDA modeling and "research," "explor," "engag," and "curriculum" in Topics 3, 4, 6 in stm/gamma modeling.   
2. **In what domains PBL is deployed** Topics 5, 7, 8 in LDA modeling and topics 1, 9 in stm/gamma lay out the domains covering linguistic, science, math, etc.    
3. **Who is involved in PBL** It is suggested that a wide range of parties are involved in the talk of PBL. Particularly, topic 10 in LDA modeling and Topics 2 & 13 in stm/gamma modeling showed that schools, tech organizations, and educational consulting corporations are all involved. Besides, it is worth noticing that PBL topics are mostly about k-12 education.    

## Discussion
- **Limitations**: As the "findThoughts" function failed in the last section, the concluded themes would need further investigation.  
- **Implications**: Project-based learning as a student-centered pedagogy has not only received broad attention in different domain areas but also involved wide stakeholders in contributing to its development.
- **Next Steps for Analysis**: Further studies using survey and interview engaging different participant subjects (e.g., teachers, students, coaches, administrators, principals, parents, etc) are particularly needed to expand our understanding about public opinions toward PBL.   