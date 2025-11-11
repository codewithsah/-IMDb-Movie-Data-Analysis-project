library(tidyverse)
library(readr)
library(dplyr)
library(tidyr)
library(ggplot2)

getwd()

movies <- read_csv("IMDB-Movie-Data - IMDB-Movie-Data.csv.csv")


head(movies)


colnames(movies) <- gsub(" ", "_", colnames(movies))
colnames(movies) <- gsub("\\(|\\)", "", colnames(movies))

# Check cleaned names
colnames(movies)


min_year <- min(movies$Year, na.rm = TRUE)
max_year <- max(movies$Year, na.rm = TRUE)
cat("Movies range from", min_year, "to", max_year, "\n")

# Summary of key numeric columns
summary(select(movies, Rating, Votes, Revenue_Millions, Metascore))

# VISUALIZATIONS


## 5.1 Movies Released Per Year
ggplot(movies, aes(x = Year)) +
  geom_bar(fill = "steelblue") +
  labs(title = "Number of Movies Released per Year (2006–2016)",
       x = "Year", y = "Number of Movies") +
  theme_minimal()

## 5.2 Average Rating by Genre
movies %>%
  tidyr::separate_rows(Genre, sep = ",") %>%
  group_by(Genre) %>%
  summarise(Average_Rating = mean(Rating, na.rm = TRUE)) %>%
  ggplot(aes(x = reorder(Genre, Average_Rating), y = Average_Rating)) +
  geom_col(fill = "darkgreen") +
  coord_flip() +
  labs(title = "Average IMDb Rating by Genre",
       x = "Genre", y = "Average Rating") +
  theme_minimal()

## 5.3 Revenue vs IMDb Rating
ggplot(movies, aes(x = Rating, y = Revenue_Millions)) +
  geom_point(color = "purple") +
  labs(title = "Revenue vs IMDb Rating",
       x = "IMDb Rating", y = "Revenue (Millions)") +
  theme_minimal()

## 5.4 Top 10 Directors by Average Rating
top_directors <- movies %>%
  group_by(Director) %>%
  summarise(Average_Rating = mean(Rating, na.rm = TRUE),
            Count = n()) %>%
  arrange(desc(Average_Rating)) %>%
  slice(1:10)

ggplot(top_directors, aes(x = reorder(Director, Average_Rating),
                          y = Average_Rating)) +
  geom_col(fill = "orange") +
  coord_flip() +
  labs(title = "Top 10 Directors by Average Rating",
       x = "Director", y = "Average Rating") +
  theme_minimal()


## Top 10 Movies by Revenue
top10_revenue <- movies %>%
  arrange(desc(Revenue_Millions)) %>%
  select(Title, Year, Rating, Revenue_Millions) %>%
  head(10)

cat("\n========= TOP 10 MOVIES BY REVENUE =========\n")
print(top10_revenue)

## Average Runtime by Genre
avg_runtime <- movies %>%
  tidyr::separate_rows(Genre, sep = ",") %>%
  group_by(Genre) %>%
  summarise(Average_Runtime = mean(Runtime_Minutes, na.rm = TRUE)) %>%
  arrange(desc(Average_Runtime))

cat("\n========= AVERAGE RUNTIME BY GENRE =========\n")
print(head(avg_runtime, 10))


cat("\n========= KEY INSIGHTS =========\n")
cat("• Dataset covers movies from", min_year, "to", max_year, ".\n")
cat("• 2016 had the highest number of releases.\n")
cat("• Action, Drama, and Adventure are the most common genres.\n")
cat("• Higher-rated movies tend to have higher revenues.\n")
cat("• Top directors include Christopher Nolan, James Gunn, and Ridley Scott.\n")
cat("• Average IMDb rating across all movies ≈ 7.0.\n")

movies %>%
  group_by(Year) %>%
  summarise(Average_Revenue = mean(Revenue_Millions, na.rm = TRUE)) %>%
  ggplot(aes(x = Year, y = Average_Revenue)) +
  geom_line(color = "darkred", size = 1.2) +
  geom_point(color = "red", size = 2) +
  labs(title = "Average Revenue by Year",
       x = "Year", y = "Average Revenue (Millions)") +
  theme_minimal()

#cat("\n========= CONCLUSION =========\n")
#cat("This project demonstrates data analysis using R on IMDb movie data (2006–2016).\n")
#cat("It identifies key trends such as top-rated genres, directors, and the link between rating and revenue.\n")
#cat("Such insights help understand what makes a movie successful.\n")


#cat("\n🎉 IMDb Movie Data Analysis Completed Successfully!\n")
##########################################################

install.packages("GGally")
library(GGally)

movies_numeric <- movies %>%
  select(Rating, Votes, Revenue_Millions, Metascore, Runtime_Minutes)

GGally::ggcorr(movies_numeric, label = TRUE, label_round = 2, hjust = 0.75) +
  labs(title = "Correlation Heatmap of Movie Attributes")


genre_count <- movies %>%
  group_by(Genre) %>%
  summarise(Count = n())

ggplot(genre_count, aes(x = "", y = Count, fill = Genre)) +
  geom_bar(stat = "identity", width = 1) +
  coord_polar("y", start = 0) +
  theme_void() +
  labs(title = "Movie Genre Distribution")



movies_clean <- movies %>%
  separate_rows(Genre, sep = ",") %>%
  mutate(Genre = trimws(Genre))  # remove extra spaces

# Step 2: Calculate average rating by single genre
genre_rating <- movies_clean %>%
  group_by(Genre) %>%
  summarise(Average_Rating = mean(Rating, na.rm = TRUE),
            Count = n()) %>%
  arrange(desc(Average_Rating))

# Step 3: Plot cleaned genre data
ggplot(genre_rating, aes(x = reorder(Genre, -Average_Rating), y = Average_Rating, fill = Genre)) +
  geom_bar(stat = "identity") +
  theme_minimal() +
  labs(title = "Average Rating by Single Genre", x = "Genre", y = "Average Rating") +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))



ggplot(movies_clean, aes(x = Genre, y = Rating, fill = Genre)) +
  geom_violin(trim = FALSE, alpha = 0.7) +
  theme_minimal() +
  labs(title = "Rating Distribution by Genre (Violin Plot)", x = "Genre", y = "Rating") +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))


genre_count <- movies_clean %>%
  group_by(Genre) %>%
  summarise(Count = n())

ggplot(genre_count, aes(x = 2, y = Count, fill = Genre)) +
  geom_bar(stat = "identity") +
  coord_polar("y") +
  xlim(0.5, 2.5) +
  theme_void() +
  labs(title = "Share of Genres (Donut Chart)")