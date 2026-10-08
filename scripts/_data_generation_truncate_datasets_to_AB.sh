# Run in terminal (cmd), 
# using "./_data_generation_truncate_datasets_to_AB.sh"

export HOMEREPO="basket_trial_crossover_design_GITHUB" # !! update with custom path
# ------------------------------------------------
# for file in ...
for filename in $(ls $HOMEREPO/outcomes/Main_datagen/CROSSOVER/); do

  # copy file
  newname=${filename/'.csv'/'_parallel.csv'}
  cp $HOMEREPO/outcomes/Main_datagen/CROSSOVER/$filename $HOMEREPO/outcomes/Main_datagen/parallel/$newname;

  # remove rows with period == period_2
  awk -F"," '$4 != "\"1\""' $HOMEREPO/outcomes/Main_datagen/parallel/$newname > temp.csv && mv temp.csv $HOMEREPO/outcomes/Main_datagen/parallel/$newname

done;



