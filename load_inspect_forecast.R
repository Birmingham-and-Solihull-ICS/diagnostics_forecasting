library(tidyverse)
library(fpp3)
library(ggtime)
library(readr)
library(BSOLutils)


dids_import <- read_csv("data/dids_import.csv",
                        col_types = cols(Effective_Snapshot_Date = col_date(format = "%d/%m/%Y")),
                        na = c("null", "NULL", "na", "N/A", "NA")
)




MRI <-
    dids_import |>
    filter(Diagnostic_Test_Name == "MRI",
           Commissioner_Code == "D2P2L",
           year(Effective_Snapshot_Date) > 2022) |>
    mutate(month =
               yearmonth(
                   as.Date(
                       paste0("01-",
                              month(Effective_Snapshot_Date),
                              "-",
                              year(Effective_Snapshot_Date)),
                       "%d-%m-%Y"),
               ),
           #week = yearweek(Effective_Snapshot_Date, )

    ) |>
    group_by(Diagnostic_Test_Name, month) |>
    summarise(Activity = sum(Activity)) |>
    arrange(month) |>
    as.data.frame() |>
    as_tsibble(index = month)


duplicates(MRI, index = month)

autoplot(MRI)



# Check for gaps
has_gaps(MRI)
scan_gaps(MRI)




#### Seasonality and autocorrelation ####
# Seasonality
MRI |>
    gg_season(Activity)

# lags
MRI |>
    gg_lag(Activity, geom = "point")

# Autocorrelation
MRI |> ACF(Activity) |> autoplot()
MRI |> ACF(Activity, lag_max = 3) |> autoplot()



MRI_clean <- MRI |>
    fill_gaps() |>
    mutate(Activity = as.numeric(Activity))

# Decomposition plot for ETS
dcmp <-
    MRI |>
    model(stl = STL(Activity ~ season(window = "periodic")))


components(dcmp) |> autoplot()

# diagnoses
is_regular(MRI)
has_gaps(MRI)
scan_gaps(MRI)
interval(MRI)
nrow(MRI)
summary(MRI$Activity)


summary(MRI$Activity)
MRI |> filter(is.na(Activity))


MRI |>
    model(
        classical_decomposition(Activity, type = "additive")
    ) |>
    components() |>
    autoplot()





#### Models ####

fit <-
    MRI |>
    model(
        Holt_damped = ETS(Activity ~ error("A") + trend("Ad") +
                                  season("N")),

        Holt_winters = ETS(Activity ~ error("A") + trend("A") +
                                  season("A")),

        Holt_winters_damped = ETS(Activity ~ error("A") + trend("Ad") +
                               season("A")),

        multiplicative_error_damped = ETS(Activity ~ error("M") + trend("Ad") +
                                        season("A"))
    )

fc <- fit |> forecast(h = "3 years")
fc |>
    autoplot(MRI, level = NULL) +
    labs(title = "MRI forecast for Black Country ICB",
         y = "Activity") +
    guides(colour = guide_legend(title = "Forecast"))

report(fit)
