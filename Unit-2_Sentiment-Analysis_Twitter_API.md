---
title: "People's Sentiment toward PBL on Twitter"
author: "Lili Wang"
date: "3/10/2021"
output:
  ioslides_presentation: default
  slidy_presentation: default
---

```{r setup, include=FALSE}
knitr::opts_chunk$set(echo = FALSE)
```
```{r, echo=FALSE, message=FALSE, warning=FALSE}
library(dplyr)
library(readr)
library(tidyr)
library(rtweet)
library(writexl)
library(readxl)
library(tidytext)
library(textdata)
library(ggplot2)
library(scales)
library(wordcloud2)
library(dataedu)
library(forcats)

pbl_tweets<-read_xlsx("C:/Users/Vicky/Documents/data/pbl_tweets.xlsx")
pbl_tweets<-filter(pbl_tweets,lang=="en")
pbl_text<-select(pbl_tweets,status_id,screen_name,created_at,text)
tweet_tokens<-pbl_text %>%
  unnest_tokens(out=word,input=text,token="tweets")
tidy_tweets<-tweet_tokens %>%
  anti_join(stop_words,by="word") %>%
  filter(!word=="amp")
```
## Questions
1. What key words do people talk about in terms of project-based learning (PBL)?
2. What are the sentiment when people talk about PBL? 

## Methods
**Data Source**: The recent 5000 tweets that are related to PBL on Twitter using Twitter API.

**Data Processing**: Tokenized, tidied text, and sentiment analysis.

**Data Analysis**: Word Counts, Term Frequency, Dictionary

# Findings
## Words Used to Describe PBL
```{r,message=FALSE,, warning=FALSE}
wordcloud_count<-tidy_tweets %>%
  count(word,sort=T) %>%
  filter(n>=50) %>%
  select(word,n)
wordcloud2(wordcloud_count)
```

## Top 20 Words Twitter Users Mentioned Related to PBL
```{r,message=FALSE,warning=FALSE}
wordcloud_count %>%
  filter(n>70) %>%
  mutate(word=reorder(word,n)) %>%
  ggplot(aes(n,word))+
  geom_col(fill = dataedu_colors("darkblue"))+
  labs(x=NULL)
```

\newpage
## Sentiment Words Used to Describe PBL
```{r,echo=FALSE, message=FALSE, warning=FALSE}
afinn<-get_sentiments("afinn")
sentiment_afinn<-inner_join(tidy_tweets,afinn,by="word")
word_cloud<-sentiment_afinn %>%
  group_by(word) %>%
  count(word,sort=T)%>%
  inner_join(afinn,by="word")%>%
  mutate(wtvalue=n*value) %>%
  filter(wtvalue>20)
```
```{r}
wordcloud2(word_cloud)
```

## Calling to Join
```{r,echo=FALSE}
pbl_quotes<-pbl_text %>%
  select(text) %>%
  filter(grepl('join',text))
```
"Guess who just joined the High Quality Project Based Learning campaign." 

"At Drone Legends we measure twice, code twice, fly, assess and repeat! Comprehensive, integrated #STEM  education is in full force here! Our new STEM Fundamentals curriculum is inquiry-based and project-based learning at its best! Come join us!"

"It's not too late to join us! Don't miss our 11AM session featuring @SupSingh from @FUESDSchools who will discuss ideas for fostering student connectedness to content, classmates, and careers through #PBL. Join or register for a recording!"

## PBL is Engaging
```{r,echo=FALSE}
pbl_quotes_engage<-pbl_text %>%
  select(text) %>%
  filter(grepl('engage',text))
```
"Project-based learning at WHS boosts cooperative learning skills and student engagement to help students become active, life-long learners."

"In the real world of work--how many projects can a person deeply engage with and/or manage? May have implications on how many simultaneous #PBL projects a student should be working on or how many types of classes someone should have in a week."

"Project-based learning engages and motivates your English language learners." 

## People Love PBL
```{r,echo=FALSE}
pbl_quotes_wt<-pbl_text %>%
  select(text) %>%
  filter(grepl('love',text))
```
"honestly I am so entrenched in what school is now it’s hard to think or dream outside of that box- I need to be better at that. Would love more choice, project based learning as the norm and wrap around services for Ss and families." 

"pblchat So powerful, and would love to hear more about restorative justice. Was this a protocol/ practice you already had in place or were trying for the first time?" 

"@CJDteaches That's a great way to hold students accountable that I hadn't thought of! I love how it also helps to incorporate digital citizenship and literacy into the process."

## Proportion of Positive & Negative Tweets
```{r,message=FALSE,, warning=FALSE}
afinn_sentiment<-sentiment_afinn %>%
  filter(value!=0) %>%
  mutate(sentiment=if_else(value<0,"negative","positive"))
afinn_counts<-afinn_sentiment %>%
  count(sentiment)
afinn_counts %>%
  ggplot(aes(x="",y=n,fill=sentiment)) +
  geom_bar(width=.6,stat="identity")+
  labs(title="Project-based Learning",
       subtitle="Proportion of Positive & Negative Tweets")+
  coord_polar(theta="y")+
  theme_void()
```

## Words Unique to PBL by Sentiment

```{r,message=FALSE,, warning=FALSE}
sentiment_token<-word_cloud %>%
  filter(value!=0) %>%
  select(!wtvalue) %>%
  mutate(sentiment=if_else(value>0,"positive","negative"))%>%
  relocate(sentiment) %>%
  select(!value)

proportion<-sentiment_token %>%
  group_by(sentiment) %>%
  mutate(proportion=n/sum(n))
proportion %>%
  group_by(sentiment) %>%
  slice_max(proportion,n=5)%>%
  ungroup() %>%
  ggplot(aes(proportion,fct_reorder(word,proportion),fill=sentiment))+
  geom_col(show.legend=FALSE)+
  facet_wrap(~sentiment,ncol=2,scales="free") +
  labs(y=NULL)
```

## Conclusion
1. People are concerned about **learning** and  **studies** when talking about PBL.
2. Overall, people hold a positive attitude towards PBL by calling folks to **join**, expressing their **love** about PBL, and appreciate the **engagement** of PBL.
3. However, PBL also seems to be a **risk** or **challenge** to teachers that sometimes they find it **hard**.

## Discussion
- **Limitations**: While able to provide quick insight into a large number of responses, analysis raised as many questions as it answered.  
- **Implications**: While People are generally positive to PBL, they might also feel frustrated. 
- **Next Steps for Analysis**: Dig into reasons leading to negative sentiment.