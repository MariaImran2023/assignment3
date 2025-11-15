install.packages(c("data.table","DBI","RMySQL","ggplot2"))

install.packages("data.table")
library(data.table)


film      <- fread("C:\\Users\\Hp\\Downloads\\ass3\\film.csv")
language  <- fread("C:\\Users\\Hp\\Downloads\\ass3\\language.csv")
inventory <- fread("C:\\Users\\Hp\\Downloads\\ass3\\inventory.csv")
rental    <- fread("C:\\Users\\Hp\\Downloads\\ass3\\rental.csv")
customer  <- fread("C:\\Users\\Hp\\Downloads\\ass3\\customer.csv")
store     <- fread("C:\\Users\\Hp\\Downloads\\ass3\\store.csv")
payment   <- fread("C:\\Users\\Hp\\Downloads\\ass3\\payment.csv")
staff     <- fread("C:\\Users\\Hp\\Downloads\\ass3\\staff.csv")
address   <- fread("C:\\Users\\Hp\\Downloads\\ass3\\address.csv")
city      <- fread("C:\\Users\\Hp\\Downloads\\ass3\\city.csv")

install.packages("bit64")
library(bit64)

#q1
films_pg_long <- film[rating == "PG" & rental_duration > 5]
head(films_pg_long)

#q2
avg_rental_by_rating <- film[, .(avg_rental_rate = mean(rental_rate, na.rm = TRUE)), by = rating][order(rating)]
avg_rental_by_rating

#q3
film_lang <- merge(film, language, by = "language_id", all.x = TRUE)
films_per_language <- film_lang[, .(film_count = .N), by = name][order(-film_count)]
setnames(films_per_language, "name", "language")
films_per_language

#q4
customers_store <- customer[, .(customer_id, customer_name = paste(first_name, last_name), store_id)]
head(customers_store)

#added address
store_addr <- merge(store, address, by = "address_id", all.x = TRUE)
store_addr_city <- merge(store_addr, city, by = "city_id", all.x = TRUE)
store_addr_city[, store_full_address := paste(address, city, sep = ", ")]

customers_store_full <- merge(customer,
                              store_addr_city[, .(store_id, store_full_address)],
                              by = "store_id",
                              all.x = TRUE)
customers_store_full[, .(customer_id, customer_name = paste(first_name, last_name), store_id, store_full_address)]

#q5
payments_staff <- merge(payment, staff, by = "staff_id", all.x = TRUE)
payments_staff[, staff_name := paste(first_name, last_name)]
payments_display <- payments_staff[, .(amount, payment_date, staff_name)]
head(payments_display[order(-as.POSIXct(payment_date))], 20)

#q6
rented_inventory <- unique(rental[, .(inventory_id)])
rented_inventory_film <- merge(inventory, rented_inventory, by = "inventory_id", all.x = FALSE)
rented_films_ids <- unique(rented_inventory_film$film_id)
films_not_rented <- film[!film_id %in% rented_films_ids]
films_not_rented

#q7
library(ggplot2)
films_by_rating <- film[, .N, by = rating][order(rating)]
ggplot(films_by_rating, aes(x = rating, y = N)) +
  geom_bar(stat="identity") +
  labs(title = "Number of Films by Rating", x = "Rating", y = "Number of Films")

ggsave("fig_films_by_rating.png", width = 6, height = 4)
