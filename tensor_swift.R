library(tensorflow)
library(keras3)
library(ggplot2)
library(dplyr)
library(tidyr)
library(rsample)
#This is a 50/50 split method
data_split <- mostswift%>%
  initial_split(prop = .8)

#assign the split data to two categories
training_data <- training(data_split)
validation_data <- testing(data_split)

## define vocab size (this is parameter to play with)
vocab_size = 50000

tokenizer <- text_tokenizer(num_words = vocab_size) %>% 
  fit_text_tokenizer(training_data$song_lyric)

training_seq <- texts_to_sequences(tokenizer, training_data$song_lyric)
valid_seq <- texts_to_sequences(tokenizer, validation_data$song_lyric)
all_seq<-texts_to_sequences(tokenizer, mostswift$song_lyric)

#song 4 in words
validation_data$song_lyric[137]
#lilwayne song 4 in numbers
valid_seq[137]

library(stringr)
library(purrr)
## calculate training comments lengths
song_length <- training_seq %>% 
  map(~ str_split(.x, pattern = " ", simplify = TRUE)) %>% 
  map_int(length)

## plot comments length distribution
tibble(song_length = song_length)%>% 
  ggplot(aes(song_length))+
  geom_histogram(binwidth = 20)+
  theme_minimal()+
  ggtitle("Training data song length distribution")


## define max_len
max_len = 1000

x_train <- pad_sequences(training_seq, maxlen = max_len, padding = "post")
x_test <- pad_sequences(valid_seq, maxlen = max_len, padding = "post")
x_all <- pad_sequences(all_seq, maxlen = max_len, padding = "post")

y_train <- training_data %>% 
  select(5:10) %>% 
  as.matrix()

# define embedding size
emb_size = 64

## define model
model <- keras_model_sequential() %>% 
  layer_embedding(
    input_dim = vocab_size,
    output_dim = emb_size
  ) %>%
  layer_global_average_pooling_1d() %>%
  layer_dense(units = 32, activation = "relu") %>%
  layer_dense(units = 6, activation = "softmax")

model %>% compile(
  optimizer = "adam",
  loss = "kl_divergence",
  metrics = c("mean_absolute_error")
)

history <- model %>% 
  fit(x_train,
      y_train,
      epochs = 100,
      batch_size = 16,
      validation_split = 0.05,
      verbose = 0) 


predicted_classes<-model %>% predict(x_test) %>% k_argmax()
#GO GET IT
classesX<-predicted_classes$numpy
predicted_classes
V<-as.numeric(predicted_classes)

#now our analysis
validator<-data.frame(V, validation_data)

#because this ran python on the back end, it is ZERO indexed
validator<-validator %>% 
  mutate(".pred_class" = if_else(V == 0, "Taylor Swift", ifelse(V==1, "Chili Peppers", 
                                                                ifelse(V==2, "Lil Wayne", ifelse(V==3, "Vulfpeck",
                                                                                                 ifelse(V == 4, "Kanye West", "Usher"))))))

#made the data longer so I can plot it easily
plot_validator<-validator |> pivot_longer(-c(V,six_id,album_name,track_name,song_lyric,.pred_class))

plot_validator %>% 
  #filter out all the wrong stuff or it will just give us a ton of rainbow dots
  filter(value ==1) |> 
  ggplot(aes(name, .pred_class, colour= name))+geom_jitter()
