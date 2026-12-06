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
        self.population_table['available'] = self.population_table['value'].copy()
        self.population_table['discharged'] = 0
        self.cdc = []
        self.neighbors = []
        self.external_admissions = 0
        self.cumulative_external_admissions = 0
        self.requests = self.satisfied = self.unsatisfied = 0
        self.cumulative_requests = self.cumulative_unsatisfied = 0

    @property
    def eligible_population(self):
        return self.population_table.loc[self.population_table.care_hours > 0]

    @property
    def remaining_patients(self):
        return int(self.eligible_population.available.sum())

    @property
    def cumulative_admitted(self):
        return int((self.eligible_population.value - self.eligible_population.available).sum())

    @property
    def cumulative_discharged(self):
        return int(self.population_table.discharged.sum())

    def select_facility(self, profile):
        if self.cdc: # it verifies if the cdc exists, not if it is satured
            candidates = [c for c in self.cdc if c.available_spots_for(profile) > 0]
        else:
            eligible_neighbors = [
                d for d in self.neighbors
                if any(c.available_spots_for(profile) > 0 for c in d.cdc)
            ]
            if not eligible_neighbors:
                return None
            destination = self.model.random.choice(eligible_neighbors)
            candidates = [c for c in destination.cdc if c.available_spots_for(profile) > 0]
        return self.model.random.choice(candidates) if candidates else None

    def step(self):
        self.external_admissions = 0
        self.requests = self.satisfied = self.unsatisfied = 0
        unsuccessful = []
        for _ in range(self.model.requests_per_district):
            eligible = self.population_table.loc[
                (self.population_table.care_hours > 0) &
                (self.population_table.available > 0)
            ]
            if eligible.empty:
                break
            selected = eligible.sample(n=1, weights='available', random_state=self.model.rng)
            i = selected.index[0]
            profile = selected.iloc[0].to_dict()
            profile['profile_index'] = i
            self.population_table.at[i, 'available'] -= 1
            self.requests += 1
            facility = self.select_facility(profile)
            if facility is not None and facility.provide_assistance(profile):
                self.satisfied += 1
                if facility.distretto != self.distretto:
                    self.external_admissions += 1
                    self.cumulative_external_admissions += 1
                continue
            self.unsatisfied += 1
            unsuccessful.append(i)
        for i in unsuccessful:
            self.population_table.at[i, 'available'] += 1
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
#        self.spot_capacity = model.spots_per_cdc
        self.occupied_spots = []
        self.admissions = self.discharges = self.hours_provided = 0
        self.n_infermieri = int(max(7, self.district.population / 5000))
        self.spot_capacity = int((self.n_infermieri * 36) / (24 * 7)) #spots_per_cdc
        self.capacity_by_condition = None
        if model.specialization == 'min_specialization':
            conditions = [   
                ("diab=yes", "hf=no"),
                ("diab=no", "hf=yes"),
                ("diab=yes", "hf=yes")]
            base, remainder = divmod(self.spot_capacity, 3)
            self.capacity_by_condition = dict.fromkeys(conditions, base)
            for condition in self.model.random.sample(conditions, remainder):
                self.capacity_by_condition[condition] += 1

        elif model.specialization == 'max_specialization':
            conditions = [
                ("diab=yes", "hf=no"),
                ("diab=no", "hf=yes"),
                ("diab=yes", "hf=yes")]
            eligible = self.district.eligible_population
            counts = eligible.groupby(['diab', 'hf'])['value'].sum()
            weights = [int(counts.get((d.split('=')[1], h.split('=')[1]), 0))
                       for d, h in conditions]
            # With no eligible residents, use equal shares as a fallback.
            if sum(weights) == 0:
                weights = [1, 1, 1]
            total = sum(weights)
            self.share_by_condition = dict(zip(conditions, [w / total for w in weights]))
            # Largest remainder allocation, using exact integer arithmetic.
            quotas = [divmod(self.spot_capacity * w, total) for w in weights]
            self.capacity_by_condition = dict(zip(conditions, [q[0] for q in quotas]))
            remaining = self.spot_capacity - sum(self.capacity_by_condition.values())
            order = list(range(len(conditions)))
            self.model.random.shuffle(order)  # Random tie-breaking only.
            order.sort(key=lambda i: quotas[i][1], reverse=True)
            for i in order[:remaining]:
                self.capacity_by_condition[conditions[i]] += 1

    def available_spots_for(self, profile):
        if self.model.specialization == 'no_specialization':
            return self.available_spots
        condition = (
            f"diab={profile['diab']}",
            f"hf={profile['hf']}"
            )
        occupied = sum(
            (
                f"diab={p['diab']}",
                f"hf={p['hf']}"
             ) == condition
            for p in self.occupied_spots
        )
        return self.capacity_by_condition.get(condition, 0) - occupied

    @property
    def available_spots(self):
        return self.spot_capacity - len(self.occupied_spots)

    def provide_assistance(self, profile):
        if self.available_spots_for(profile) <= 0:
            return False
        patient = {k: v for k, v in profile.items() if k not in ('value', 'available', 'discharged')}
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
            if patient['remaining_hours'] == 0:
                origin = self.model.districts[patient['distretto']]
                origin.population_table.at[patient['profile_index'], 'discharged'] += 1
        self.occupied_spots = [p for p in self.occupied_spots if p['remaining_hours'] > 0]
        self.discharges = self.hours_provided - len(self.occupied_spots)


class PopulationModel(mesa.Model):
    def __init__(self, output_csv, shapefile, cdc_excel, sep=';', seed=None,
                 requests_per_district=10, spots_per_cdc=100,
                 specialization="no_specialization"):
        super().__init__(seed=seed)
        if specialization not in ("no_specialization", "min_specialization", "max_specialization"):
            raise ValueError("Invalid specialization scenario")
        self.specialization = specialization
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
        self.assign_neighbors()
        for attrs in cdc.to_dict('records'):
            district = self.districts[attrs['distretto']]
            facility = CaseComunita(self, district.geometry.representative_point(), gdf.crs, **attrs)
            self.space.add_agents(facility)
        self.total_population = int(df.value.sum())
        self.datacollector = mesa.DataCollector(model_reporters={
            'N': lambda m: m.total_population,
            'remaining_patients': lambda m: sum(d.remaining_patients for d in m.districts.values()),
            'cumulative_admitted': lambda m: sum(d.cumulative_admitted for d in m.districts.values()),
            'cumulative_discharged': lambda m: sum(d.cumulative_discharged for d in m.districts.values()),
            'N_cdc': lambda m: len(m.agents_by_type.get(CaseComunita, [])),
            'requests': lambda m: sum(d.requests for d in m.districts.values()),
            'patients_assisted': lambda m: sum(d.satisfied for d in m.districts.values()),
            'external_admissions': lambda m: sum(d.external_admissions for d in m.districts.values()),
            'cumulative_external_admissions': lambda m: sum(d.cumulative_external_admissions for d in m.districts.values()),
            'unsatisfied': lambda m: sum(d.unsatisfied for d in m.districts.values()),
            'available_spots': lambda m: sum(c.available_spots for c in m.agents_by_type.get(CaseComunita, [])),
            'occupied_spots': lambda m: sum(len(c.occupied_spots) for c in m.agents_by_type.get(CaseComunita, [])),
            'hours_provided': lambda m: sum(c.hours_provided for c in m.agents_by_type.get(CaseComunita, [])),
            'discharges': lambda m: sum(c.discharges for c in m.agents_by_type.get(CaseComunita, [])),
        }, agenttype_reporters={DistrictAgent: {
            'external_admissions': 'external_admissions',
            'cumulative_external_admissions': 'cumulative_external_admissions',
            'distretto': 'distretto', 'requests': 'requests', 'satisfied': 'satisfied',
            'unsatisfied': 'unsatisfied', 'cumulative_unsatisfied': 'cumulative_unsatisfied',
            'remaining_patients': 'remaining_patients', 'cumulative_admitted': 'cumulative_admitted',
            'cumulative_discharged': 'cumulative_discharged'
        }})
        self.datacollector.collect(self)

    def assign_neighbors(self):
        # Rook adjacency: districts must share a boundary segment.
        districts = list(self.districts.values())
        for d in districts:
            d.neighbors = []
        for i, d in enumerate(districts):
            for other in districts[i + 1:]:
                if (d.geometry.touches(other.geometry) and
                    d.geometry.boundary.intersection(other.geometry.boundary).length > 0):
                    d.neighbors.append(other)
                    other.neighbors.append(d)

    def step(self):
        facilities = self.agents_by_type.get(CaseComunita, [])
        for c in facilities:
            c.step()
        self.agents_by_type[DistrictAgent].shuffle_do('step')
        for c in facilities:
            c.advance_hour()
        self.datacollector.collect(self)

    @property
    def all_patients_assisted(self):
        return all(d.remaining_patients == 0 for d in self.districts.values()) and all(
            not c.occupied_spots for c in self.agents_by_type.get(CaseComunita, [])
        )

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
                remaining_patients=int(table.loc[table.care_hours > 0, 'available'].sum()),
                cumulative_admitted=int((table.value - table.available).sum()),
                cumulative_discharged=int(table.discharged.sum()),
                receiving_care=int((table.value - table.available - table.discharged).sum()),
                n_neighbors=len(d.neighbors),
                external_admissions=d.external_admissions,
                cumulative_external_admissions=d.cumulative_external_admissions,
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
