from Fantasy_Data import merged
from Fantasy_Data import players_df_cleaned
import pandas as pd
import matplotlib.pyplot as plt
import seaborn as sns

# Package-specific dependencies
from sleeper_wrapper import League
from sleeper_wrapper import User
from sleeper_wrapper import Players
from sleeper_wrapper import Stats
from sleeper_wrapper import Drafts
from adjustText import adjust_text

league_id = 791185186862772224
draft_id = 791185186862772225
draft = League(league_id).get_all_drafts()
print(draft)
drafts_api = Drafts(draft_id=draft_id)
# Get specific draft data
draft_data = drafts_api.get_all_picks()  # Dictionary containing draft details
Draft_2022 = pd.DataFrame.from_dict(draft_data, orient='columns')
# Display the first few rows of the draft data
print(Draft_2022.columns)

Draft_2022 = Draft_2022.filter(
    ['pick_no', 'round', 'draft_slot', 'picked_by', 'player_id'])
print(Draft_2022.head())


Draft_2022_temp = pd.merge(
    Draft_2022, players_df_cleaned, how='left', on='player_id')
print(Draft_2022_temp.head())

Draft_2022_temp = Draft_2022_temp.filter(
    ['pick_no', 'round', 'draft_slot', 'fantasy_positions', 'full_name', 'player_id', 'picked_by'])
print(Draft_2022_temp.head(10))


print(merged.columns)
print(merged.head(10))
names = merged.filter(['owner_id', 'display_name'])
names = names.loc[[1, 30, 60, 90, 120, 150, 180, 210, 240, 270, 300, 330,]]
print(names.head(12))
Draft_2022_VSG = pd.merge(Draft_2022_temp, names,
                          how='left', left_on='picked_by', right_on='owner_id')
# Preview the merged DataFrame
print(Draft_2022_VSG.head(10))
new_order = ['pick_no', 'round', 'draft_slot', 'fantasy_positions',
             'full_name', 'player_id', 'display_name', 'picked_by']
Draft_2022_VSG = Draft_2022_VSG[new_order]
print(Draft_2022_VSG.head(10))
Draft_2022_VSG.to_csv('Draft_2022_VSG.csv', index=False)
