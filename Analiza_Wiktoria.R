library(tidyverse)
library(naniar)
library(validate)
library(validatetools)
library(dcmodify)
library(errorlocate)

## 2.1 Braki danych

Liczba braków w danych to `r n_miss(dane)`,
co stanowi `r pct_miss(dane)` % wszystkich danych.

vis_miss(dane, warn_large_date = FALSE)

gg_miss_fct(dane,fct=Pojazd.uszkodzony)

gg_miss_span(dane,
             Przebieg.w.km,
             span_every = 5000
             facet = Pojazd.uszkodzony)
# przyda się w danych ciągłych np zarobki, ceny, km itd. np dla płci

## 2.2 Spójność danych

#czy wiek nie jest ujemny, czy dochod nie jest ujemny, czy wiek nie przekracza 150 lat, czy dane są tylko takie i takie

reguly <- validator(
  cena >=0,
  KM >0,
  Pojemnosc.skokowa >0,
  Rok.produkcji<=2026,
  miasto %in% c("Gdańsk", "Gdynia")
)

#jeśli chcemy dane tylko z tych dwóch miast i chcemy sprawdzić czy nie ma innych, jak najwięcej reguł!! 

cf <- confront(dane, reguly)
summary(cf)
barplot(cf)

erorr_locations #nie zdążyłam reszty :(((((((((((

fixable_data <- replace_errors(retailers, rules)

sum(is.na(retailers))
sum(is.na(fixable_data))

#znalezc 3 rozszerzenia ggplot ciekawe, ggplot cookbook

ggplot(data = zbior_danych, aes(x = cecha1, y = cecha2))
#- fill - wypełnienie
#- size - rozmiar
#- color - kolor
#shape - kształt

#wykres punktowy - `geom_point`
#Obowiązkowe argumenty `aes`:
#- x
#- y

ggplot(data = zbior_danych, aes(x = cecha1, y = cecha2)) +
  geom_point() +
  xlab("Liczba klientów") +
  ylab("Sprzedaż") +
  ylim(0,20000) +
  ggtitle("Sprzedaż i liczba klientów") +
  theme_void()

ggplot(data = zbior_danych, aes(x=cecha1, 
                                y=cecha2,
                                color=czy_promocja)) +
  geom_point() +
  labs(tittle="Sprzedąz i liczba klientów",
       x = "Liczba klientów",
       y = "Sprzedaż")

#geom_histogram bin - przedziały binwidth szerokość przedziałów, alpha = 0.5 poziom przezroczystości
#geom_density - krzywa gęstości
#geom_bar - wykres słupkowy (geom_col wygląda tak samo ale trzeba samemu przeliczyć)

ggplot(data = zbior_danych, aes(x=cecha1, 
                                y=cecha2,
                                color=czy_promocja)) +
  geom_point() +
  facet_wrap ( ~ czy_promocja)

ggplot(data = zbior_danych, aes(x=cecha1, 
                                y=cecha2,
                                color=czy_promocja)) +
  geom_point() +
  facet_wrap (dzien_tyg ~ czy_promocja)

#siatka - facet_wrap lub facet_grid - drugi lepszy 
#wykres pudełkowy - geom_boxplot zmienna kategoryczna

#wykresy dla danych które będziemy chcieli analizować, plotly.com/r animowane wykresy