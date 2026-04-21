# Variables

## Dependent Variable

| ID          | Label     | Coding                                 |
| ----------- | --------- | -------------------------------------- |
| `retention` | Retention | 1 = Attrition, 2 = Retention (base: 1) |

## Independent Variables

### Fixed IVs (Sociodemographics & Distribution)

These variables are always included in the model regardless of stepwise selection.

| ID                | Label                 | Type        | Base              | Levels                                                                 |
| ----------------- | --------------------- | ----------- | ----------------- | ---------------------------------------------------------------------- |
| `iv_age`          | Age group             | Ordinal     | 2 (35–54)         | 1 = 18–34, 2 = 35–54, 3 = 55+                                          |
| `iv_gender`       | Gender                | Categorical | 1 (Women)         | 1 = Women, 2 = Non-women                                               |
| `iv_income`       | Adjusted income level | Numeric     | —                 | —                                                                      |
| `iv_education`    | Education             | Ordinal     | 2 (Bachelor's)    | 1 = Less than Bachelor's, 2 = Bachelor's, 3 = Graduate or Professional |
| `iv_children`     | Children              | Ordinal     | 1 (No)            | 1 = No, 2 = Yes                                                        |
| `iv_distribution` | Distribution channel  | Categorical | 1 (Opinion panel) | 1 = Opinion panel, 2 = Convenience, 3 = Mail, 4 = Longitudinal         |

### Flexible IVs (Travel Behavior & Lifestyle)

These variables enter the model through stepwise selection and are also used as interaction terms (interacted with `iv_distribution`).

| ID                               | Label                                  | Type        | Base              | Levels                                                                             | Source field(s)                                        |
| -------------------------------- | -------------------------------------- | ----------- | ----------------- | ---------------------------------------------------------------------------------- | ------------------------------------------------------ |
| `iv_neighborhood`                | Neighborhood                           | Ordinal     | 1 (Urban)         | 1 = Urban, 2 = Suburban, 3 = Rural/Town                                            | —                                                      |
| `iv_work_status`                 | Work status                            | Categorical | 2 (Remote Worker) | 1 = Not Working / Small Worker, 2 = Remote Worker, 3 = Hybrid Worker, 4 = Commuter | —                                                      |
| `iv_commute_frequency`           | Commute frequency                      | Numeric     | —                 | —                                                                                  | —                                                      |
| `iv_remote_work_frequency`       | Remote work frequency                  | Numeric     | —                 | —                                                                                  | —                                                      |
| `iv_ldt`                         | Long-distance trips (logged)           | Ordinal     | 1 (None)          | 1 = None, 2 = 6 trips or less, 3 = More than 6 trips                               | `e11a_ldt_leisure_{car,air,other}_2021` (sum)          |
| `iv_ridehailing`                 | Ridehailing use (logged)               | Ordinal     | 1 (Never)         | 1 = Never, 2 = Not in the last 30 days, 3 = In the last 30 days                    | `e07b_freq_ridehailing`, `e07b_freq_ridehailing_trips` |
| `iv_leisure_bus`                 | Bus use for leisure                    | Ordinal     | 2 (Available)     | 1 = Not Available, 2 = Available, 3 = Used                                         | —                                                      |
| `iv_leisure_rail`                | Rail use for leisure                   | Ordinal     | 2 (Available)     | 1 = Not Available, 2 = Available, 3 = Used                                         | —                                                      |
| `iv_walk_days`                   | Walking days (logged)                  | Ordinal     | 1 (No)            | 1 = No, 2 = Yes                                                                    | `e15b_walk_exercise_days_week` (>0 → Yes)              |
| `iv_bike_days`                   | Biking days (logged)                   | Ordinal     | 1 (No)            | 1 = No, 2 = Yes                                                                    | `e15d_bike_exercise_days_week` (>0 → Yes)              |
| `iv_online_shopping_non_grocery` | Online shopping — non-grocery (logged) | Ordinal     | 1 (None)          | 1 = None, 2 = 4 times or less, 3 = More than 4 times                               | `f01a_freq_online_non_grocery_home_2021`               |
| `iv_online_shopping_grocery`     | Online shopping — grocery (logged)     | Ordinal     | 1 (None)          | 1 = None, 2 = 4 times or less, 3 = More than 4 times                               | `f01f_freq_online_grocery_home_2021`                   |

## Attitude Indicators

Likert-scale items used as indicators in the measurement model (PCA). Items `att_10` and `att_23` are attention checks and are excluded from analysis.

PCA configuration: 7 dimensions, varimax rotation; variables with maximum absolute loading < 0.3 across all components are iteratively dropped.

| ID       | Statement                                                                                                         |
| -------- | ----------------------------------------------------------------------------------------------------------------- |
| `att_01` | I like trying things that are new and different.                                                                  |
| `att_02` | My schedule makes it hard or impossible for me to use public transportation.                                      |
| `att_03` | I like walking.                                                                                                   |
| `att_04` | I definitely want to own a car.                                                                                   |
| `att_05` | Getting regular exercise is very important to me.                                                                 |
| `att_06` | We should raise the cost of driving to reduce the negative impacts of driving on the environment.                 |
| `att_07` | I like driving a car.                                                                                             |
| `att_08` | I always think about ways in which I can reduce my impact on the environment.                                     |
| `att_09` | Traffic congestion is a major problem in the region where I live.                                                 |
| `att_10` | _(Attention check — excluded)_                                                                                    |
| `att_11` | I am fine with not owning a car, as long as I can use/rent one any time I need it.                                |
| `att_12` | I like riding a bike.                                                                                             |
| `att_13` | I prefer to live in a spacious home, even if it is farther from public transportation and many places I go.       |
| `att_14` | To me, a car is just a way to get from place to place.                                                            |
| `att_15` | I am against giving more space to pedestrians and cyclists on the road network if it implies less space for cars. |
| `att_16` | I prefer to be a driver rather than a passenger.                                                                  |
| `att_17` | Most of the time, I have no reasonable alternative to driving.                                                    |
| `att_18` | I like the idea of public transit as a means of transportation for me.                                            |
| `att_19` | I like to be among the first people to have the latest technology.                                                |
| `att_20` | I make efforts to adjust my schedule (e.g., leave earlier/later than needed) to avoid traffic congestion.         |
| `att_21` | I am generally satisfied with my transportation options.                                                          |
| `att_22` | I like the idea of having stores, restaurants, and offices mixed among the homes in my neighborhood.              |
| `att_23` | _(Attention check — excluded)_                                                                                    |
| `att_24` | Having Wi-Fi and/or good internet access on my mobile phone everywhere I go is essential to me.                   |
| `att_25` | I am willing to pay more money to have a quicker trip.                                                            |
| `att_26` | I'll stretch my budget to buy something new and exciting.                                                         |
| `att_27` | We should raise the price of driving to provide funding for better public transportation.                         |
| `att_28` | If I felt protected from car traffic, I would ride a bicycle more often.                                          |
| `att_29` | I am less likely to drive if parking is difficult or expensive.                                                   |
| `att_30` | I am generally satisfied with my life.                                                                            |
