library(readxl)
library(tsviz)
library(ggplot2)




monthly_data <- read_excel("monthly_data.xlsx", 
                           sheet = "ts")



attach(monthly_data)




eclampsia <- as.ts(monthly_data$Severe_preeclampsia_ECLAMPSIA, start= 2016, frquency=12 )


# Plot the time series using ggplot
ggplot(monthly_data , aes(x = periodname, y = Severe_preeclampsia_ECLAMPSIA)) +
  geom_line(color = "steelblue", size = 1) +
  labs(
    title = "Eclampsia Time Series Plot",
    x = "Time",
    y = "Eclampsia Cases"
  ) +
  geom_smooth(method = "lm", se = FALSE, color = "red", size = 1) 


###############33
library(prophet)


m <- prophet(eclampsia)
eclamp <- data.frame(  ds = seq(as.Date('2016-01-01'), as.Date('2025-04-01'), by = 'm') , y=
                         monthly_data$`Severe_pre-eclampsia /ECLAMPSIA`)


m<- prophet(eclamp)

future <- make_future_dataframe(m, periods = 6)

forecast <- predict(m, future)
plot(m, forecast)



###########################

library(keras)

library(tensorflow)
install_tensorflow()

# Normaliser la série
eclampsia_scaled <- scale(eclampsia)

# Transformer en matrice
data <- as.numeric(eclampsia_scaled)

# Fonction pour créer les séquences
create_sequences <- function(data, n_steps) {
  X <- list()
  y <- list()
  for (i in 1:(length(data) - n_steps)) {
    X[[i]] <- data[i:(i + n_steps - 1)]
    y[[i]] <- data[i + n_steps]
  }
  return(list(
    X = array(unlist(X), dim = c(length(X), n_steps, 1)),
    y = array(unlist(y), dim = c(length(y), 1))
  ))
}

# Paramètres
n_steps <- 10
seqs <- create_sequences(data, n_steps)
X <- seqs$X
y <- seqs$y


# Définir le modèle
model <- keras_model_sequential() %>%
  layer_lstm(units = 50, activation = "relu", input_shape = c(n_steps, 1)) %>%
  layer_dense(units = 1)

# Compilation
model %>% compile(
  loss = "mse",
  optimizer = "adam"
)

# Entraînement
model %>% fit(X, y, epochs = 200, verbose = 0)

###############################################################

library(torch)

a <- monthly_data$`Severe_pre-eclampsia /ECLAMPSIA`[38:112]

# Transformer la série en vecteur
x <- as.numeric(scale(a))

# Création des séquences
make_sequences <- function(data, input_size) {
  X <- list()
  y <- list()
  for (i in 1:(length(data) - input_size)) {
    X[[i]] <- data[i:(i + input_size - 1)]
    y[[i]] <- data[i + input_size]
  }
  X <- torch_tensor(do.call(rbind, X))$unsqueeze(3)  # [n, input_size, 1]
  y <- torch_tensor(unlist(y))$unsqueeze(2)          # [n, 1]
  list(X = X, y = y)
}

input_size <- 10
data <- make_sequences(x, input_size)
X <- data$X
y <- data$y

# Définir un modèle LSTM
net <- nn_module(
  initialize = function() {
    self$lstm <- nn_lstm(input_size = 1, hidden_size = 20, num_layers = 1, batch_first = TRUE)
    self$fc <- nn_linear(20, 1)
  },
  forward = function(x) {
    out <- self$lstm(x)
    h <- out[[1]][ , dim(out[[1]])[2], ]
    self$fc(h)
  }
)

model <- net()
optimizer <- optim_adam(model$parameters, lr = 0.01)
loss_fn <- nn_mse_loss()

# Entraînement
for (epoch in 1:200) {
  model$train()
  optimizer$zero_grad()
  output <- model(X)
  loss <- loss_fn(output, y)
  loss$backward()
  optimizer$step()
  if (epoch %% 20 == 0) cat("Epoch", epoch, "Loss:", loss$item(), "\n")
}

# Prédiction
last_seq <- tail(x, input_size)
input <- torch_tensor(matrix(last_seq, nrow = 1))$unsqueeze(3)
model$eval()
pred <- model(input)
predicted <- as.numeric(pred)
cat("Valeur prédite :", predicted, "\n")


# Créer un vecteur avec la vraie valeur observée et la valeur prédite
obs_vs_pred <- data.frame(
  Moment = c("Réelle", "Prédite"),
  Valeur = c(tail(x, 1 + 1)[2], predicted)
)

ggplot(obs_vs_pred, aes(x = Moment, y = Valeur, fill = Moment)) +
  geom_col(width = 0.5) +
  labs(title = "Comparaison valeur réelle vs prédite",
       y = "Valeur normalisée (z-score)",
       x = "") +
  theme_minimal()


predicted_original <- predicted * attr(scale(a), "scaled:scale")
                                     + attr(scale(a), "scaled:center")
