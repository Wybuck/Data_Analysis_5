# Calculate the probability that the sample is less than 30 
pnorm(30, mean = 32, sd = 1)

# Calculate the sample mean is between 237 and 243
pnorm(243, mean = 240, sd = 2.5)-pnorm(237, mean = 240, sd = 2.5)

library(tidyverse)
install.packages("infer")
library(infer)

population <- tibble(
  hip = c(rep("Infection", 19560), rep("No Infection", 632440))
)

ggplot(population, aes(x = hip))+
  geom_bar()+
  labs(x = "", y = "Count", 
        title = "Ceramic hip patients who develop infection")

population %>%
  count(hip) %>%
  mutate (p = n/sum(n))

samp1 <- population %>%
  sample_n(400)

ggplot(samp1, aes(x = hip))+
  geom_bar()+
  labs(x = "", y = "Count", 
       title = "Ceramic hip patients who develop infection")

samp2 <- population %>%
  sample_n(400)

ggplot(samp2, aes(x = hip))+
  geom_bar()+
  labs(x = "", y = "Count", 
       title = "Ceramic hip patients who develop infection")

sample_props400 <- population %>%
  rep_sample_n(size = 400, reps = 10000, replace = TRUE) %>%
  count(hip) %>%
  mutate(p_hat = n/sum(n)) %>%
  filter(hip == "Infection")

ggplot(sample_props400, aes(x = p_hat)) +
  geom_histogram(binwidth = 0.01) +
  labs(x = "p_hat (Develops infection)", 
       title = "Sampling Distribution of p_hat", 
       subtitle = "Sample size = 400, Number of samples = 10,000")

sample_props_small <- population %>%
  rep_sample_n(size = 100, reps = 15, replace = TRUE) %>%
  count(hip) %>%
  mutate(p_hat = n/sum(n)) %>%
  filter(hip == "Infection")

sample_props_small

pnorm(0.02, mean = 0.03, sd = 0.0085)

pnorm(0.08, mean = 0.03, sd = 0.0085, lower.tail = FALSE)

pnorm(0.06, mean = 0.03, sd = 0.0085)-pnorm(0.02, mean = 0.03, sd = 0.0085)
