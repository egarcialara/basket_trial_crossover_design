# Run in terminal (cmd), 
# using "./edit_datasets_to_AB_truncate.sh"


# ------------------------------------------------
# for file in ...
for filename in $(ls data_generation/data/crossover/); do

  # copy file
  newname=${filename/'.csv'/'_parallel.csv'}
  cp data_generation/data/crossover/$filename data_generation/data/parallel/$newname;

  # remove rows with period == period_2
  awk -F"," '$4 != "\"1\""' data_generation/data/parallel/$newname > temp.csv && mv temp.csv data_generation/data/parallel/$newname

done;



