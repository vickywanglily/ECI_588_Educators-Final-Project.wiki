
---
title: "Educators' Recommendations to Improve Online Learning Effectiveness"
author: "Lili Wang"
date: "February 15, 2021"
subtitle: A Text Analysis of Open-Ended Survey Responses
output: ioslides_presentation
---

```{r setup, include=FALSE}
knitr::opts_chunk$set(echo = FALSE)
```

```{r, echo=FALSE, message=FALSE, warning=FALSE}
library(tidyverse)
library(dplyr)
library(tidytext)
library(dataedu)
library(ggplot2)
library(wordcloud2)
library(forcats)

opd_survey<-read.csv("C:/Users/Vicky/Documents/data/opd_survey.csv")

opd_token<-opd_survey %>%
  slice(-1,-2) %>%
  select(Role, Q37) %>%
  na.omit() %>%
  unnest_tokens(word,Q37)

opd_clean<-opd_token %>%
  anti_join(stop_words)

opd_count<-opd_clean %>%
  count(Role, word, sort=TRUE)
```


## Questions

1. What aspects did online learning participants recommend to improve with respect to effectiveness?
2. Did educator roles recommend differently with respect to online learning effectiveness?

## Methods

**Data Source**: Items pertaining to educator role and recommendations to improve online learning effectiveness on RttT Online Resources Survey.

**Data Processing**: Tokenized and tidied text

**Data Analysis**: Word Counts & Term Frequency-Inverse Document Frequency

# Findings

## Words Used to Describe Educators' Recommendations

![](img/cloud-clean.png){width="75%"}

```{r}
wordcloud_count<-opd_count %>%
  filter(n>45) %>%
  select(word, n) 

wordcloud2(wordcloud_count,
           color=ifelse(wordcloud_count[,2]>50,
                        'black','gray'))

```

## Top 20 Words

```{r}
wordcloud_count %>%
  filter(n>215) %>%
  mutate(word=reorder(word,n)) %>%
  ggplot(aes(n,word)) +
  geom_col() +
  labs(x="Word Counts",y="null",
       title="20 Most Frequently Used Words Educators 
       Mentioned to Improve Online Learning Effectiveness")+
  theme_minimal()
```

## More appropriate videos

```{r}
opd_quotes_videos<-opd_survey %>%
  slice(-1,-2) %>%
  select (Q37) %>%
  filter(grepl('videos',Q37)) %>%
  count(Q37,sort=TRUE) %>%
  filter(n>2)
```

"More videos"

"I teach in a self contained classroom none of the videos, and few instructional practices were directly relevant or useful."

"To make the reading less extensive and to enhance interactive ways and strategies to enjoy learning about the standards, without having to read page after page, and to improve the videos. Looking at a static image while you hear someone speaking is not motivating at all."

"I teach in a self contained classroom none of the videos, and few instructional practices were directly relevant or useful."

## Shorter and clearer organized module

```{r}
opd_quotes_module<-opd_survey %>%
  slice(-1,-2) %>%
  select (Q37) %>%
  filter(grepl('module',Q37)) %>%
  count(Q37,sort=TRUE) %>%
  filter(n>1)
```

"shorter module."

"I do not understand the online blog/journal aspect of this module."

"face-to-face discussions at school level after completing the modules."

"I do not understand the online blog/journal aspect of this module."

## More examples

```{r}
opd_quotes_examples<-opd_survey %>%
  slice(-1,-2) %>%
  select (Q37) %>%
  filter(grepl('examples',Q37)) %>%
  count(Q37,sort=TRUE) %>%
  filter(n>1)
```

"More examples."

" Having examples of all content areas in mathematics that relate to the level in which teachers are teaching."

"Have more examples of scoring different subjects."

"A choice in which sample documents/videos to view and work with; I would have enjoyed a sample HS english document (although I downloaded some copies from the list of examples provided at the end of the module)."

## Words Emphasized by educator role

```{r, message=FALSE}
opd_proportion<-opd_count %>%
  group_by(Role) %>%
  mutate(proportion=n/sum(n))

opd_words<-opd_count %>%
  group_by(Role) %>%
  summarize(total=sum(n)) %>%
  na.omit() 

opd_total<-left_join(opd_proportion,opd_words)

opd_tf_idf<-opd_total %>%
  bind_tf_idf(Role,word,n)

opd_tf_idf %>%
  group_by(Role) %>%
  slice_max(tf_idf,n=5) %>%
  ungroup() %>%
  mutate(Role=as.factor(Role),word=reorder_within(word,tf_idf,Role)) %>%
  ggplot(aes(word,tf_idf,fill=Role)) +
  geom_col(show.legend=FALSE)+
  facet_wrap(~Role,ncol=3,scales="free") +
  coord_flip() +
  scale_x_reordered() +
  labs(title="Words Unique to Each Online Learning Role",
       x="tf_idf value",y=NULL)
```

## Conclusions

1. Educators suggested more appropriate **videos** and  **examples** needed to be provided.
2. Educators seemed to be confused by the **modules** and recommended it to be provided more organized.
3. Use of words like easier, shorter, effective, and interactive suggests educators valued the **convenience** and **engagement** of online professional development.
4. Educators (teachers,school executive, school staff, and college faculty and staff) seemed not to differ much in terms of their recommendations. 

## Discussion

- **Limitations**: While able to provide quick insight into a large number of responses, analysis raised as many questions as it answered.  
- **Implications**: Online learning providers need to improve design in aspects of providing more appropriate videos and examples and organize clearer modules. 
- **Next Steps for Analysis**: Dig into recommendations by different educator roles.
