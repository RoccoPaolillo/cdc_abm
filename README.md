Geo-spatial agent-based model for vertical and horizonthal care of community-based hospitals (Case di Comunità) in Lazio, Italy

The simulation is initialized with synthetic population of gender, age, diabetes (diab) and heart failure (hf) from opensalutelazio.it for ASL districts (nuovi_dati for raw data)

cdc_abm.py the simulation with shape-filed based agents DistrictAgent, CaseComunità. 
Each step() cycle corresponds to 1 hour, where each DistrictAgent sends a number of requests_per_district to their CdC. If there are no CdC, to the closest ones.
Eligible population for asking requests is sorted by health profiles: only diab requires 1 hour treatment, only hf requires 2 hours treatment, both diseases requires 3 hours treatment.
Each cdc has a number of spots available each hour due to the personnel available during an hypothetical 12 hours turn:
* n_infermieri allocati per CasaComunità (cdc):  int(max(7, self.district.population / 5000)) (because the estimates from DM 77/2022 and Lazio region point to 1 nurse each 5000 inhabitants and minimal 7)
* spot_capacity = int((self.n_infermieri * 36) / (12 * 7))  (computed on week working hours of a nurse on a 12 hours shift for 7 days)
  
Patients "admitted" occupy a spot for a time depending on their health profiles before being "discharged" so that they can be "remaining" in cure for more cycles occupying spots to other patients "unsatisfied" that are rejected and can be admitted at further cycles.
Results concern the number of admitted, remaining, discharged and unsatisfied patients
The distribution of spots can be set to three scenarios:
* no_specialization (horizonthal care): the spots are occupied by who comes first, there is not specialization
* min_specialization (minimal vertical care): the distribution of spots is equal among the health condition. Each condition has a 33% of the available spots reserved, only those with that condition are admitted to that spot
* max_specialization (maximal vertical care): the distribution of spots resembles that of the health profiles of eligible population in the district (e.g. if 45% of eligible population is diab only, 45% of spots are for diab only). The admission is conditional to the health profile as above

Example model run:
model_max = PopulationModel(
    output_csv="output.csv",
    shapefile="distretti_allineato.shp",
    cdc_excel="CdC_Lazio_distretti_corr.xlsx",
    seed=42,
    requests_per_district=50,
    spots_per_cdc=100, # not actually used
    specialization="max_specialization" 
)

run of model for 360 steps (12 hours shift for 30 days):
for _ in range(360):
model_max.step()

In `results_specialization_yupiter.zip` thE results for running on the server on the threee specialization conditions at spatial scales for 360 steps (simulation 12 hours shift for 1 month = (12*30) = 360):
* results_no12/min12/max12 = at regional level
* results_district_no12/min12/max12 = for each district level
* results_conditions_no12/min12/max12long = for each health condition within each district
