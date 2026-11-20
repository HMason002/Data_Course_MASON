    ### Class Notes 3


library(palmerpenguins)
library(ggplot2)
library(tidyverse)


penguins |> 
  ggplot(aes(x = body_mass_g,
             fill = species)) +
  geom_density(alpha = 0.5)

?t.test


t.test(body_mass_g ~ sex, data = penguins)

aov1 = aov(formula = body_mass_g ~ species,
           data = penguins)

str(aov1)
summary(aov1)

## Generalized linear model, shows how an action leads to an affect
glm()

# Linear Model
lm()

mod1 = glm(formula = body_mass_g ~ species,
           data = penguins)


str(mod1)
mod1
summary(mod1)

# test run the model (t.test & glm) and calculate avg body_mass_g
t.test(body_mass_g ~ species, data = penguins)

penguins |> 
  group_by(species) |> 
  summarise(avg_mass = mean(body_mass_g, na.rm = T))

penguins |> 
  drop_na(body_mass_g) |>  
  filter(species == "Adelie") |> 
  pluck("body_mass_g") |> 
  mean()


relevel()

penguins$species = relevel(penguins$species, ref = "Gentoo")

mod2 = glm(formula = body_mass_g ~ species,
           data = penguins)
summary(mod2)

install.packages("easystats")
library(easystats)

report(mod2)
performance(mod2)
check_model(mod2)

mod2$model$body_mass_g
mod2$coefficients
mod2$effects
mod2$fitted.values

plot(mod2$model$body_mass_g,
     mod2$fitted.values)

dat_pen = penguins
dat_pen = data.frame(species = c(rep("Gentoo",  3),
                                 rep("Adelie", 3),
                                 rep("Chinstrap", 3)))

dat_pen$pred = predict(mod2, dat_pen)
mod2$coefficients

# using 'mpg' 
## does engine displacement (displ) affect city milage

view(mpg)

mpg1 = glm(formula = cty ~ displ,
           data = mpg)
summary(mpg1)

report(mpg1)
performance(mpg1)
check_model(mpg1)
mpg1$coefficients
mpg1$effects
mpg1$fitted.values

range(mpg$displ)
unique(mpg$displ)

mpg |> 
  ggplot(aes(x = displ,
             y = cty)) +
  geom_point() +
  geom_smooth(method = 'lm') +
  annotate(geom = 'text',
           x = 6, y = 30,
           label = 'R^2 = 0.64') +
  scale_x_continuous(limits = c(0, 8), expand = c (0, 0))

dat_car = data.frame(displ = 0:100)
dat_car$pred_mpg = predict(mpg1, dat_car)

## build a model to predict cty

view(mpg)

mpg0 = glm(formula = cty ~ displ,
           data = mpg)

mpg1 = glm(formula = cty ~ displ + trans,
           data = mpg)

mpg2 = glm(formula = cty ~ displ + trans + cyl,
           data = mpg)

mpg3 = glm(formula = cty ~ displ + cyl + drv + year,
           data = mpg)

summary(mpg1)
report(mpg1)
performance(mpg1)
check_model(mpg1)

compare_performance(mpg0, mpg1, mpg2, mpg3) |>  plot()

modl1 = glm(data = mpg, formula = cty ~ displ*cyl)
summary(modl1)

mpg |> 
  ggplot(aes(x = displ, y = cty, color = factor(cyl))) +
  geom_point() +
  geom_smooth(method = 'glm')

## cty = displ, cyl
##build these three models (simple, additive, interactive)
## predict the cty using each model


cty1 = glm(data = mpg,
          formula = cty ~ displ)

cty2 = glm(data = mpg,
          formula = cty ~ cyl)

cty3 = glm(data = mpg,
           formula = cty ~ displ + cyl)

cty4 = glm(data = mpg,
           formula = cty ~ displ*cyl)

compare_performance(cty1, cty2, cty3, cty4) |> plot()
mpg_full = mpg

mpg_full$pred1 = predict(cty1, mpg_full)
mpg_full$pred2 = predict(cty2, mpg_full)
mpg_full$pred3 = predict(cty3, mpg_full)
mpg_full$pred4 = predict(cty4, mpg_full)

mpg_full |> 
  ggplot(aes(x = displ, y =pred1, color = factor(cyl))) +
  geom_point()

mpg_full |> 
  ggplot(aes(x = displ, y =pred2, color = factor(cyl))) +
  geom_point()

mpg_full |> 
  ggplot(aes(x = displ, y =pred3, color = factor(cyl))) +
  geom_point()

mpg_full |> 
  ggplot(aes(x = displ, y =pred4, color = factor(cyl))) +
  geom_point()

## plot three model together
view(mpg_full)

mpg_long = mpg_full |> 
  pivot_longer(cols = pred1:pred4,
               names_to = "prediction_model",
               values_to = "predicted_cty")

mpg_long |> 
  ggplot(aes(x = displ,
             y = predicted_cty,
             color = factor(cyl))) +
  geom_point() +
  geom_smooth() +
  facet_wrap(~prediction_model)

mpg_long |> 
  ggplot(aes(x = displ,
             y = predicted_cty,
             color = factor(cyl))) +
  geom_point() +
  facet_wrap(~prediction_model)

mpg_long |> 
  ggplot(aes(x = displ,
             y = predicted_cty,
             color = factor(cyl))) +
  geom_smooth(method = 'glm') +
  facet_wrap(~prediction_model)

mpg_long |> 
  ggplot(aes(x = displ,
             y = predicted_cty,
             color = factor(cyl))) +
  geom_point() +
  geom_point(aes(y = predicted_cty), color = 'black') +
  facet_wrap(~prediction_model)

best_model = glm(data = mpg,
                 formula = cty ~ displ*year*cyl*trans*drv*class)

library(MASS)

step = stepAIC(best_model)


## does body_mass_g difference between penguin species

penguins |> 
  ggplot(aes(x = body_mass_g,
             fill = species)) +
  geom_density(alpha = 0.5)

t.test(body_mass_g ~ sex, data = penguins)

aov1 = aov(formula = body_mass_g ~ species,
           data = penguins)
summary(aov1)

mod1 = glm(formula = body_mass_g ~ species,
           data = penguins)
summary(mod1)

## logistic regression (out = t/f)

peng = penguins

peng2 = peng |> 
  mutate(Gentoo = case_when(species == "Gentoo" ~ TRUE,
                            TRUE ~ FALSE)) |> View()
names(peng2)

mod_log = glm(data = peng2,
              formula = Gentoo ~ bill_length_mm + bill_depth_mm + flipper_length_mm + body_mass_g,
              family = 'binomial')
summary(mod_log)
peng2$pred = predict(mod_log, peng2, type = 'response')

view(peng2)

peng2 |> 
  ggplot(aes(body_mass_g, y = pred, color = species)) +
  geom_point()

mod_log2 = glm(data = peng2,
              formula = Gentoo ~ bill_length_mm + body_mass_g,
              family = 'binomial')

peng2$pred = predict(mod_log2, peng2, type = 'response')

peng2 |> 
  ggplot(aes(body_mass_g, y = pred, color = species)) +
  geom_point()

## is your model accurate?

peng3 = peng2 |> 
  mutate(outcome = case_when(pred > 0.75 ~ 'Gentoo',
                             pred < 0.25 ~ 'Not Gentoo',
                             TRUE ~ 'idk'))

peng3 |> 
  mutate(correct = case_when(species == 'Gentoo' & outcome == 'Gentoo' ~ 'correct',
                             species != 'Gentoo' & outcome == 'Not Gentoo' ~ 'correct',
                             TRUE ~ 'incorrect')) |> 
  pluck('correct') |> 
  table()




