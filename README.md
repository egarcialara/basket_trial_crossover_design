# Basket trial - crossover design

This is the repository with the scripts used for the article 
"Borrowing methods in basket trials using a crossover design for substudies: an efficient approach for rare diseases?"


### How to run

1. Install dependencies, if required. See DESCRIPTION
2. Go to `examples/` for simulation 1 or 2.



### Repository structure
```
.
│
├── examples/
│   ├── example_sim_1.Rmd  # for the first simulation (full exchangeability)
│   └── example_sim_2.Rmd  # for the second simulation (realistic scenarios)
├── scripts/
│   ├── data_analysis 
│   └── data_generation
│
├── DESCRIPTION  # with minimum requirements to run the programs
└── README.md
```



### Package installation

devtools::install_deps() can be used to install all the required packages, 
or manually from the list in `DESCRIPTION`.


