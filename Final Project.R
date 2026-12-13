#Author: Leah Kim 
#Topic: Effect of Tariffs 

#Load packages 
library(dplyr)
library(tidyverse)
library(ggplot2)
library(lattice)
library(httr2)
library(jsonlite)

#Set wd 
setwd('/Users/leahkim/Desktop/academics ✩ ° ｡⋆/PAI 741/Assignments /Final Project')

#API Key for Census Data 
Sys.setenv("CENSUS_API_KEY"="a91e257d8f0ff66ff6f0d638b058e0d459e851e1")
file.edit("~/.Renviron")
nchar(Sys.getenv("CENSUS_API_KEY"))
key <- Sys.getenv("CENSUS_API_KEY")
dir.create("raw_data", recursive = TRUE, showWarnings = FALSE)

#Pull countries and month/flows
get_month <-function(flow, year, month) {
  mm <- str_pad(month, 2, pad="0")
  file_name <- paste0("raw_data/", flow, "_", year, "_", mm, ".csv")
  
  #Read in the month 
  if(file.exists(file_name)) {
    return(read_csv(file_name, col_types = cols(.default = "c")))
  }
  
  #Imports and exports 
  if(flow == "imports") {
    vars <- "CTY_CODE,CTY_NAME,I_COMMODITY,I_COMMODITY_LDESC,GEN_VAL_MO"
  } else {
    vars <- "CTY_CODE,CTY_NAME,E_COMMODITY,E_COMMODITY_LDESC,ALL_VAL_MO"
  }
  
  url<-paste0("https://api.census.gov/data/timeseries/intltrade/", flow, "/hs",
              "?get=", vars,
              "&YEAR=", year,
              "&MONTH=", mm, 
              "&COMM_LVL=HS2",
              "&key=", key)
  
  raw <- fromJSON(url)
  df <- as.data.frame(raw[-1, ])
  names(df) <- raw[1, ]
  
  df <- df|>
    mutate(flow = flow, year = year, month = month)
  
  write_csv(df, file_name)
  Sys.sleep(0.5)
  return(df)
}

#Make another get month variable that has a longer timeout 
options(timeout = 300)
get_month_safe <- function(flow, year, month) {
  tryCatch(get_month(flow, year, month),
           error = function(e) {
             message("FAILED: ", flow, " ", year, "-", month)
             return(NULL)
           })
}
test <- get_month("imports", 2018, 4)
glimpse(test)
#Years, imports, and exports objects 
#Years: focusing on 2018 and 2025 
years <- c(2017:2019, 2023:2025)
imports_list <- list()
exports_list <- list()

for(y in years) {
  for(m in 1:12) {
    if(y==2025 & m > 10) next
    imports_list[[length(imports_list) + 1]] <- get_month_safe("imports", y, m)
    exports_list[[length(exports_list) + 1]] <- get_month_safe("exports", y, m)
  }
}

#Make imports and rename 
imports <- imports_list |>
  map(\(x) mutate(x, year = as.character(year), month=as.character(month))) |>
  bind_rows() |>
  rename(commodity = I_COMMODITY,
         commodity_description = I_COMMODITY_LDESC,
         value = GEN_VAL_MO)

#Make exports and rename 
exports <- exports_list |>
  map(\(x) mutate(x, year = as.character(year), month=as.character(month))) |>
  bind_rows() |>
  rename(commodity = E_COMMODITY,
         commodity_description = E_COMMODITY_LDESC,
         value = ALL_VAL_MO)

trade <- bind_rows(imports, exports) |>
  mutate(value = as.numeric(value), 
         year = as.numeric(year),
         month = as.numeric(month))

glimpse(trade)
count(trade, flow, year)

#Load more packages for the data 
install.packages(c("countrycode", "rnaturalearth", "rnaturalearthdata", "sf", "igraph"))
library(lubridate)
library(countrycode)
library(sf)
library(rnaturalearth)
library(igraph)

#Add ISO country codes (so there's no NA)
trade2 <- trade |>
  mutate(iso3 = countrycode(CTY_NAME, "country.name", "iso3c",
                            custom_match = c("KOSOVO" = "KOS",
                                             "MICRONESIA" = "FSM",
                                             "GAZA STRIP ADMINISTERED BY ISRAEL" = "PSE",
                                             "WEST BANK ADMINISTERED BY ISRAEL" = "PSE")),
         chapter = suppressWarnings(as.numeric(commodity)))
trade2 <- trade2 |>
  filter(CTY_NAME != "AUSTRALIA AND OCEANIA")
#Check what didn't match 
trade2 |> filter(is.na(iso3)) |> distinct(CTY_NAME) |> print(n = 50)

trade2 <- trade2 |>
  filter(!is.na(iso3), !is.na(chapter), chapter <= 97)

#Group the products into broader groups 
trade2 <- trade2 |>
  mutate(group = case_when(
    chapter <= 24 ~ "Agriculture & food",
    chapter <= 27 ~ "Minerals & energy",
    chapter <= 40 ~ "Chemicals & plastics",
    chapter <= 49 ~ "Wood, paper & leather",
    chapter <= 67 ~ "Textiles & apparel",
    chapter <= 71 ~ "Stone, glass & gems",
    chapter <= 83 ~ "Metals",
    chapter <= 85 ~ "Machinery & electronics", 
    chapter <= 89 ~ "Vehicles & transport", 
    TRUE ~ "Instruments & misc."
  ))

#Compare April-December before and then April-December after 
trade2 <- trade2 |>
  mutate(
    event = case_when(year %in% 2017:2019 ~ "2018",
                      year %in% 2023:2025 ~ "2025"),
    period = case_when(year %in% c(2017, 2024) & month >= 4 & month <= 10 ~ "pre",
                       year %in% c(2018, 2025) & month >= 4 & month <= 10 ~ "post")
  )

#Top 25 partners per event, by total trade (imports + exports) in the PRE period 
top25 <- trade2 |>
  filter(period == "pre") |>
  group_by(event, iso3, CTY_NAME) |>
  summarise(total = sum(value, na.rm = TRUE), .groups = "drop") |>
  group_by(event) |>
  slice_max(total, n = 25) |>
  ungroup()

#Plot 1: Each country's share of total US imports, pre vs. post 
#Create share change object 
share_change <- trade2 |>
  filter(flow == "imports", !is.na(period)) |>
  group_by(event, period) |>
  mutate(total_imports = sum(value, na.rm=TRUE)) |>
  group_by(event, period, iso3, CTY_NAME) |>
  summarise(share = sum(value, na.rm = TRUE) / first(total_imports) * 100,
            .groups = "drop") |>
  pivot_wider(names_from = period, values_from = share, values_fill = 0) |>
  mutate(change = post-pre)

#Make world object
world <- ne_countries(scale = "medium", returnclass = "sf")

world_map <- world |> filter(adm0_a3 != "ATA")

#Make world data object and merge 
world_data <- world |>
  inner_join(share_change, by = c("adm0_a3" = "iso3"))

#Plot 1 
fig1 <- ggplot() + 
  geom_sf(data = world_map, fill = "grey90", color = "gray40", linewidth = 0.15) +
  geom_sf(data = world_data, aes(fill = change), color = "grey20", linewidth = 0.2) + 
  facet_wrap(~event, ncol = 1) + 
  scale_fill_gradient2(low = "hotpink", mid = "white", high = "slateblue2",
                      midpoint = 0, limits = c(-3, 3), oob = scales::squish,
                      name = "Change in share\n(percentage points)") + 
  labs(title = "Change in share of US imports by partner country",
       subtitle = "Apr-Dec after tariffs vs. Apr-Dec before") + 
  theme_void() + 
  theme(legend.position = "bottom", 
        strip.text = element_text(face = "bold", size = 12),
        plot.title = element_text(face = "bold"))
fig1

#Plot 2: Line graph of imports over time 
#Create monthly object
monthly <- trade2 |>
  filter(flow == "imports", !is.na(event)) |>
  group_by(event, year, month, group) |>
  summarise(value = sum(value, na.rm = TRUE), .groups = "drop") |>
  mutate(date = make_date(year, month, 1)) |>
  group_by(event, group) |>
  mutate(index = 100 * value / mean(value[year %in% c(2017, 2023)])) |>
  ungroup()

#Create tariff objects with the enactments I'm looking at 
tariff_dates <- tibble(event = c("2018", "2025"), 
                       date = as.Date(c("2018-03-23", "2025-03-04")))

#Choose product groups that was most affected by tariffs 
select <- c("Metals", "Machinery & electronics", "Vehicles & transport", 
            "Agriculture & food")

#Plot 2 & 3: Re-filter the monthly data to include the selected data 

plot_event <- function(ev, tariff_dates, plot_title, chapters, focus_label, base_year) {
  df <- trade2 |>
    filter(flow == "imports", event == ev) |>
    mutate(category = if_else(chapter %in% chapters, focus_label, "All other imports")) |>
    group_by(year, month, category) |>
    summarise(value = sum(value, na.rm = TRUE), .groups = "drop") |>
    mutate(date = make_date(year, month, 1)) |>
    group_by(category) |>
    mutate(index = 100 * value/mean(value[year == base_year])) |>
    ungroup()
  
  #Plotting time
    ggplot(df, aes(x = date, y = index, color = category)) + 
    geom_hline(yintercept = 100, color = "gray70") + 
    geom_vline(xintercept = as.Date(tariff_dates), linetype = "dashed", color="gray30") +
    annotate("text", x=as.Date(tariff_dates), y = Inf, 
             label = "Tariffs begin", hjust = -0.05, vjust = 1.5, size=3) + 
    geom_line(linewidth = 0.9) +
    scale_x_date(date_breaks = "6 months", date_labels = "%b\n%Y") + 
    scale_color_manual(values = setNames(c("#d6336c", "gray55"), 
                                         c(focus_label, "All other imports"))) + 
    labs(title = plot_title, x=NULL, y=paste0("Index (", base_year, " average = 100)"), color = NULL) + 
    theme_minimal() +
    theme(legend.position = "bottom")
}

fig2 <- plot_event("2018", "2018-03-23", "Steel and aluminum imports vs. all other imports",
                   c(72, 76), "Steel & aluminum", 2017)
fig3 <- plot_event("2025", "2025-03-04", "Machinery & electronics imports vs. all other imports", 
                   c(84, 85), "Machinery & electronics", 2023)

fig2  
fig3

#Plots 4 & 5: Focus on imports from China vs. everyone else 
plot_event <- function(ev, tariff_dates, plot_title, chapters, focus_label, base_year) {
  df <- trade2 |>
    filter(flow == "imports", event == ev) |>
    mutate(category = if_else(iso3 == "CHN", "China", "All other imports")) |>
    group_by(year, month, category) |>
    summarise(value = sum(value, na.rm = TRUE), .groups = "drop") |>
    mutate(date = make_date(year, month, 1)) |>
    group_by(category) |>
    mutate(index = 100 * value/mean(value[year == base_year])) |>
    ungroup()
  
  #Plotting time
  ggplot(df, aes(x = date, y = index, color = category)) + 
    geom_hline(yintercept = 100, color = "gray70") + 
    geom_vline(xintercept = as.Date(tariff_dates), linetype = "dashed", color="gray30") +
    annotate("text", x=as.Date(tariff_dates), y = Inf, 
             label = "Tariffs begin", hjust = -0.05, vjust = 1.5, size=3) + 
    geom_line(linewidth = 0.9) +
    scale_x_date(date_breaks = "6 months", date_labels = "%b\n%Y") + 
    scale_color_manual(values = setNames(c("#ee2c2c", "gray55"), 
                                         c("China", "All other imports"))) + 
    labs(title = plot_title, x=NULL, y=paste0("Index (", base_year, " average = 100)"), color = NULL) + 
    theme_minimal() +
    theme(legend.position = "bottom")
}

fig4 <- plot_event("2018", "2018-03-23", "Steel and aluminum imports vs. all other imports",
                   c(72, 76), "Steel & aluminum", 2017)
fig5 <- plot_event("2025", "2025-03-04", "Machinery & electronics imports vs. all other imports", 
                   c(84, 85), "Machinery & electronics", 2023)

fig4  
fig5

#Plot 6: Network 
make_network <- function(ev) {
  
  partners <- top25$iso3[top25$event == ev]
  
  edges <- trade2 |>
    filter(flow == "imports", event == ev, !is.na(period), iso3 %in% partners) |>
    group_by(from = str_to_title(CTY_NAME), to = group, period) |>
    summarise(value = sum(value, na.rm = TRUE), .groups = "drop") |>
    pivot_wider(names_from = period, values_from = value, values_fill = 0) |>
    #change to in $ billions
    mutate(change = (post-pre)/1e9) |>
    group_by(from) |>
    #each partner's top 3 products 
    slice_max(post, n = 3) |>
    ungroup()
  
  #Order the nodes by size 
  partner_order <- edges |> group_by(from) |> summarise(t = sum(post)) |>
    arrange(desc(t)) |> pull(from)
  group_order <- edges |> group_by(to) |> summarise(t = sum(post)) |>
    arrange(desc(t)) |> pull(to)
  
  plot6 <- graph_from_data_frame(edges |> select(from, to, post, change), directed = FALSE)
  
  #Make the layout
  lay <- matrix(0, nrow = vcount(plot6), ncol = 2)
  y_partner <- seq(1, -1, length.out = length(partner_order))
  y_group <- seq(1, -1, length.out = length(group_order))
  
  for (i in seq_len(vcount(plot6))) {
    nm <- V(plot6)$name[i]
    if (nm %in% partner_order) {
      lay[i, ] <- c(-1, y_partner[match(nm, partner_order)])
    } else {
      lay[i, ] <- c(1, y_group[match(nm, group_order)])
    }
  }
  
  is_partner <- V(plot6)$name %in% partner_order
  
  #Styling
  V(plot6)$color <- ifelse(is_partner, "grey", "grey")
  V(plot6)$label.degree <- ifelse(is_partner, pi, 0)
  E(plot6)$width <- 1+10 *E(plot6)$post/max(E(plot6)$post)
  E(plot6)$color <- ifelse(E(plot6)$change >= 0,
                           adjustcolor("steelblue", alpha.f = 0.7),
                           adjustcolor("darkorange3", alpha.f = 0.7))
  
  #Making values for the legend for the width 
  max_val <- max(E(plot6)$post)
  legend_vals <- c(0.1, 0.5, 1) * max_val
  legend_widths <- 1 + 10 * legend_vals/max_val
  legend_labels <- paste0("$", round(legend_vals/1e9, 1), "B")
  
  png(paste0("network_", ev, ".png"), width = 2400, height = 1800, res=200)
  par(mar = c(1, 1, 3, 1))
  plot(plot6, layout = lay, asp = 0, xlim = c(-1.9, 1.9), ylim = c(-1.6, 1),
       vertex.size = 6,
       vertex.label.cex = 0.8,
       vertex.label.color = "black", 
       vertex.label.family = "sans", 
       vertex.label.degree = V(plot6)$label.degree, 
       vertex.label.dist = 4, 
       main = paste0(ev, " tariffs: top US import partners and product groups"))

  #Legend 1: color 
  legend("bottomleft", inset=c(0.05, 0.02), legend = c("Import value rose", "Import value fell"),
         col = c("steelblue", "darkorange3"), lwd = 4, horiz = TRUE, 
         title = "Edge color: change from pre to post period", bty="n")
  
  #Legend 2: width 
  legend("bottomright", inset = c(0.05,0.02),
         legend = legend_labels,
         col = "gray70", lwd = legend_widths, title = "Edge width: import value", bty="n")
  
  dev.off()
}

make_network("2025")
make_network("2018")

#Plot : Partner import shares 
fig7 <- share_change |>
  inner_join(top25, by = c("event", "iso3", "CTY_NAME")) |>
  filter(event == "2025") |>
  mutate(CTY_NAME = fct_reorder(CTY_NAME, change)) |>
  ggplot(aes(y = CTY_NAME)) + 
  geom_segment(aes(x=pre, xend=post, yend=CTY_NAME), color="gray70") + 
  geom_point(aes(x=pre, color = "Before"), size = 3) + 
  geom_point(aes(x=post, color="After"), size = 3) + 
  scale_color_manual(values = c("Before" = "steelblue", "After" = "hotpink"), name = NULL) + 
  labs(title = "Share of US imports by partner, before vs. after",
       x = "Share of total US imports (%)", y = NULL) + 
  theme_minimal()
fig7

dir.create("figures", showWarnings = FALSE)
ggsave("figures/figure1.png", plot = fig1, width = 8, height = 5, dpi = 300)
ggsave("figures/figure2.png", plot = fig2, width = 8, height = 5, dpi = 300)
ggsave("figures/figure3.png", plot = fig3, width = 8, height = 5, dpi = 300)
ggsave("figures/figure4.png", plot = fig4, width = 8, height = 5, dpi = 300)
ggsave("figures/figure5.png", plot = fig5, width = 8, height = 5, dpi = 300)
ggsave("figures/figure7.png", plot = fig7, width = 8, height = 5, dpi = 300)
