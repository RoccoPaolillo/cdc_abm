import mesa
import mesa_geo as mg
import pandas as pd
import geopandas as gpd


class DistrictAgent(mg.GeoAgent):
    def __init__(self, model, geometry, crs, distretto, population_table):
        super().__init__(model, geometry, crs)
        self.distretto = distretto
        self.population_table = population_table.copy().reset_index(drop=True)
        self.population = int(self.population_table['value'].sum())
        self.population_table['care_hours'] = (
            self.population_table['diab'].eq('yes').astype(int)
            + 2 * self.population_table['hf'].eq('yes').astype(int)
        )
        self.eligible_population = self.population_table.loc[
            (self.population_table.care_hours > 0) & (self.population_table.value > 0)
        ].copy()
        self.profiles = self.eligible_population.to_dict('records')
        self.weights = [p['value'] for p in self.profiles]
        self.cdc = []
        self.requests = self.satisfied = self.unsatisfied = 0
        self.cumulative_requests = self.cumulative_unsatisfied = 0

    def step(self):
        self.requests = self.satisfied = self.unsatisfied = 0
        if not self.profiles:
            return
        # Independent requests sampled in proportion to profile population.
        selected = self.model.random.choices(
            self.profiles, weights=self.weights, k=self.model.requests_per_district
        )
        for profile in selected:
            self.requests += 1
            candidates = [c for c in self.cdc if c.available_spots > 0]
            if candidates:
                facility = self.model.random.choice(candidates)
                if facility.provide_assistance(profile):
                    self.satisfied += 1
                    continue
            self.unsatisfied += 1
        self.cumulative_requests += self.requests
        self.cumulative_unsatisfied += self.unsatisfied


class CaseComunita(mg.GeoAgent):
    def __init__(self, model, geometry, crs, **attrs):
        super().__init__(model, geometry, crs)
        for k, v in attrs.items():
            setattr(self, k, v)
        self.district = model.districts[self.distretto]
        self.district.cdc.append(self)
        self.x, self.y = geometry.x, geometry.y
        self.location_is_proxy = True
        self.spot_capacity = model.spots_per_cdc
        self.occupied_spots = []
        self.admissions = self.discharges = self.hours_provided = 0

    @property
    def available_spots(self):
        return self.spot_capacity - len(self.occupied_spots)

    def provide_assistance(self, profile):
        if self.available_spots <= 0:
            return False
        patient = {k: v for k, v in profile.items() if k != 'value'}
        patient['remaining_hours'] = int(profile['care_hours'])
        self.occupied_spots.append(patient)
        self.admissions += 1
        return True

    def step(self):
        # Reset hourly counters, not occupancy.
        self.admissions = self.discharges = self.hours_provided = 0

    def advance_hour(self):
        # Deliver one hour of care to each admitted patient.
        self.hours_provided = len(self.occupied_spots)
        for patient in self.occupied_spots:
            patient['remaining_hours'] -= 1
        self.occupied_spots = [p for p in self.occupied_spots if p['remaining_hours'] > 0]
        self.discharges = self.hours_provided - len(self.occupied_spots)


class PopulationModel(mesa.Model):
    def __init__(self, output_csv, shapefile, cdc_excel, sep=';', seed=None,
                 requests_per_district=10, spots_per_cdc=100):
        super().__init__(seed=seed)
        if not isinstance(requests_per_district, int) or requests_per_district < 0:
            raise ValueError('requests_per_district must be a nonnegative integer')
        if not isinstance(spots_per_cdc, int) or spots_per_cdc <= 0:
            raise ValueError('spots_per_cdc must be a positive integer')
        self.requests_per_district = requests_per_district
        self.spots_per_cdc = spots_per_cdc
        df = pd.read_csv(output_csv, sep=sep, dtype=str)
        df['value'] = df['value'].astype(int)
        if (df.value < 0).any():
            raise ValueError('Negative population counts')
        for col in ('diab', 'hf'):
            df[col] = df[col].str.strip().str.lower()
            if not df[col].isin(['yes', 'no']).all():
                raise ValueError(f'{col} must contain only yes/no')
        cdc = pd.read_excel(cdc_excel, dtype={'distretto': str})
        gdf = gpd.read_file(shapefile)
        if gdf.crs is None:
            raise ValueError('Missing shapefile CRS')
        for table in (df, cdc, gdf):
            if table.distretto.isna().any():
                raise ValueError('Missing district identifier')
            table['distretto'] = table.distretto.astype(str).str.strip()
        gdf = gdf.to_crs('EPSG:4326').dissolve(by='distretto', as_index=False)
        if gdf.geometry.isna().any() or gdf.geometry.is_empty.any() or not gdf.geometry.is_valid.all():
            raise ValueError('Invalid district geometry')
        missing = (set(df.distretto) | set(cdc.distretto)) - set(gdf.distretto)
        if missing:
            raise ValueError(f'Districts absent from shapefile: {sorted(missing)}')
        if cdc.id_cdc.isna().any() or cdc.id_cdc.duplicated().any():
            raise ValueError('Missing or duplicate id_cdc')
        self.space = mg.GeoSpace(crs='EPSG:4326')
        self.districts = {}
        for _, row in gdf.iterrows():
            population_table = df.loc[df.distretto == row.distretto]
            district = DistrictAgent(self, row.geometry, gdf.crs, row.distretto, population_table)
            self.districts[district.distretto] = district
            self.space.add_agents(district)
        for attrs in cdc.to_dict('records'):
            district = self.districts[attrs['distretto']]
            facility = CaseComunita(self, district.geometry.representative_point(), gdf.crs, **attrs)
            self.space.add_agents(facility)
        self.total_population = int(df.value.sum())
        self.datacollector = mesa.DataCollector(model_reporters={
            'N': lambda m: m.total_population,
            'N_cdc': lambda m: len(m.agents_by_type.get(CaseComunita, [])),
            'requests': lambda m: sum(d.requests for d in m.districts.values()),
            'patients_assisted': lambda m: sum(d.satisfied for d in m.districts.values()),
            'unsatisfied': lambda m: sum(d.unsatisfied for d in m.districts.values()),
            'available_spots': lambda m: sum(c.available_spots for c in m.agents_by_type.get(CaseComunita, [])),
            'occupied_spots': lambda m: sum(len(c.occupied_spots) for c in m.agents_by_type.get(CaseComunita, [])),
            'hours_provided': lambda m: sum(c.hours_provided for c in m.agents_by_type.get(CaseComunita, [])),
            'discharges': lambda m: sum(c.discharges for c in m.agents_by_type.get(CaseComunita, [])),
        }, agenttype_reporters={DistrictAgent: {
            'distretto': 'distretto', 'requests': 'requests', 'satisfied': 'satisfied',
            'unsatisfied': 'unsatisfied', 'cumulative_unsatisfied': 'cumulative_unsatisfied'
        }})
        self.datacollector.collect(self)

    def step(self):
        facilities = self.agents_by_type.get(CaseComunita, [])
        for c in facilities:
            c.step()
        self.agents_by_type[DistrictAgent].shuffle_do('step')
        for c in facilities:
            c.advance_hour()
        self.datacollector.collect(self)

    def district_summary(self, **conditions):
        rows = []
        for d in self.districts.values():
            table = d.population_table
            for key, value in conditions.items():
                table = table.loc[table[key] == value]
            capacity = sum(c.spot_capacity for c in d.cdc)
            occupied = sum(len(c.occupied_spots) for c in d.cdc)
            rows.append(dict(distretto=d.distretto, population=d.population,
                n_selected=int(table.value.sum()), n_cdc=len(d.cdc),
                requests=d.requests, satisfied=d.satisfied, unsatisfied=d.unsatisfied,
                cumulative_requests=d.cumulative_requests,
                cumulative_unsatisfied=d.cumulative_unsatisfied,
                total_capacity=capacity, occupied_spots=occupied,
                available_spots=capacity-occupied,
                occupancy_rate=occupied/capacity if capacity else float('nan'),
                hours_provided=sum(c.hours_provided for c in d.cdc),
                geometry=d.geometry))
        return gpd.GeoDataFrame(rows, geometry='geometry', crs=self.space.crs)


if __name__ == '__main__':
    model = PopulationModel('output.csv', 'distretti_allineato.shp',
                            'CdC_Lazio_distretti_corr.xlsx', seed=42)
    print(model.district_summary().drop(columns='geometry'))
    # Run manually: model.step() or for _ in range(24): model.step()
