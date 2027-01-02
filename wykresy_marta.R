library(plotly)

# WYKRES 1: Sezonowość wypadków i ofiar śmiertelnych (miesięcznie)
p_marta_1 <- Dane_wykresy %>%
  group_by(Miesiac_nazwa) %>%
  summarise(Wypadki = n(), Zabici = sum(Liczba_Zabitych)) %>%
  ggplot(aes(x = Miesiac_nazwa, y = Wypadki, group = 1)) +
  geom_col(fill = "#2b5c8f", alpha = 0.85) +
  geom_line(aes(y = Zabici * 15), color = "#d9534f", linewidth = 1.2) +
  geom_point(aes(y = Zabici * 15), color = "#d9534f", size = 3) +
  scale_y_continuous(
    name = "Liczba wypadków (słupki)",
    sec.axis = sec_axis(~ . / 15, name = "Liczba ofiar śmiertelnych (linia)")
  ) +
  labs(
    title = "Sezonowość wypadków drogowych i ofiar śmiertelnych w 2023 r.",
    subtitle = "Zestawienie miesięcznej liczby zdarzeń z liczbą zabitych",
    x = "Miesiąc"
  ) +
  theme_minimal(base_size = 12)

print(p_marta_1)
cat("\n\n**Komentarz:** Największe natężenie wypadków przypada na okres letnio-jesienny (lipiec–październik), natomiast liczba ofiar śmiertelnych utrzymuje się na podwyższonym poziomie również w miesiącach jesienno-zimowych mimo mniejszego ruchu.\n\n")

# WYKRES 2 (interaktywny): Heatmapa Dzień tygodnia x Godzina
dane_heat <- Dane_wykresy %>%
  count(Dzien_Tygodnia, Godzina_num)

p_marta_2 <- plot_ly(
  data = dane_heat,
  x = ~Godzina_num,
  y = ~Dzien_Tygodnia,
  z = ~n,
  type = "heatmap",
  colors = "YlOrRd",
  hovertemplate = paste(
    "<b>Dzień:</b> %{y}<br>",
    "<b>Godzina:</b> %{x}:00<br>",
    "<b>Liczba wypadków:</b> %{z}<extra></extra>"
  )
) %>%
  layout(
    title = "Natężenie wypadków według dnia tygodnia i godziny",
    xaxis = list(title = "Godzina zdarzenia", dtick = 2),
    yaxis = list(title = "", autorange = "reversed")
  )

print(p_marta_2)
cat("\n\n**Komentarz:** W dni robocze (szczególnie w piątki) dominują zdarzenia w godzinach popołudniowego szczytu (14:00–18:00), natomiast w piątki i soboty widoczna jest również wyraźna aktywność w godzinach nocnych (22:00–03:00).\n\n")

# WYKRES 3: Liczba wypadków wg województw i obszaru
p_marta_3 <- Dane_wykresy %>%
  count(Wojewodztwo, Obszar) %>%
  ggplot(aes(x = reorder(Wojewodztwo, n), y = n, fill = Obszar)) +
  geom_col() +
  coord_flip() +
  scale_fill_manual(values = c("Niezabudowany" = "#e69f00", "Zabudowany" = "#2b5c8f")) +
  labs(
    title = "Liczba wypadków według województw i rodzaju obszaru",
    x = NULL, y = "Liczba zdarzeń", fill = "Obszar"
  ) +
  theme_minimal(base_size = 12) +
  theme(legend.position = "top")

print(p_marta_3)
cat("\n\n**Komentarz:** Najwięcej zdarzeń odnotowano w województwach o największej liczbie ludności i gęstości sieci drogowej: mazowieckim, śląskim oraz wielkopolskim. W każdym regionie przeważają zdarzenia na obszarze zabudowanym.\n\n")

# WYKRES 4: Struktura przyczyn wypadków wg charakterystyki miejsca
p_marta_4 <- Dane_wykresy %>%
  count(Charakterystyka_Miejsca, Przyczyna_Glowna) %>%
  ggplot(aes(x = Charakterystyka_Miejsca, y = n, fill = Przyczyna_Glowna)) +
  geom_col(position = "fill") +
  coord_flip() +
  scale_y_continuous(labels = percent_format()) +
  scale_fill_brewer(palette = "Set2") +
  guides(fill = guide_legend(ncol = 2)) +
  labs(
    title = "Struktura głównych przyczyn według charakterystyki miejsca",
    x = NULL, y = "Udział procentowy", fill = "Przyczyna"
  ) +
  theme_minimal(base_size = 12) +
  theme(legend.position = "bottom")

print(p_marta_4)
cat("\n\n**Komentarz:** Na prostych odcinkach dróg i zakrętach dominuje niedostosowanie prędkości, na skrzyżowaniach nieudzielenie pierwszeństwa przejazdu, a na przejściach dla pieszych – błędy wobec pieszych oraz wejście pieszego przed pojazd.\n\n")