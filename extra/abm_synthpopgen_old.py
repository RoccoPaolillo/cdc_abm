import mesa
import pandas as pd
import mesa_geo as mg
import geopandas as gpd
import openpyxl
from shapely.geometry import Point
from shapely.prepared import prep
from collections import Counter



# districts (spatial units) treated as agents in mesa_geo
class DistrictAgent(mg.GeoAgent):
    def __init__(self,model,geometry,crs,distretto):
        super().__init__(model,geometry,crs)
        self.distretto = str(distretto)
        self.population = 0
        self.cdc = []
        self.prepared_geometry = prep(self.geometry)
        self.minx, self.miny, self.maxx, self.maxy = (
            self.geometry.bounds
        )
    
    def random_position(self):
        while True:
            x = self.model.random.uniform(
                self.minx,self.maxx)
            
            y = self.model.random.uniform(
                self.miny,self.maxy)
            
            point = Point(x,y)
            
            if self.prepared_geometry.contains(point):
                return x,y
        
    def step(self):
        pass

# class agents initialization
# **attrs dictionary from df_agents key, value
class PersonAgent(mesa.Agent):
    def __init__(self, model, **attrs):
        super().__init__(model)
        for k, v in attrs.items():
            setattr(self, k, v)
        self.distretto = str(self.distretto)
        self.district = model.districts[self.distretto]
        self.x, self.y = self.district.random_position()
        self.district.population += 1
            
        if hasattr(self,"distretto"):
            self.distretto = str(self.distretto)
        
    def step(self):
        pass

class CaseComunita(mg.GeoAgent):
    def __init__(self,model,geometry,crs,**attrs):
        super().__init__(model,geometry,crs)
        for k,v in attrs.items():
            setattr(self,k,v)
        self.distretto = str(self.distretto)
        self.district = model.districts[self.distretto]
        self.x = self.geometry.x
        self.y = self.geometry.y
        self.location_is_proxy = True
        self.district.cdc.append(self)
        
        self.daily_capacity = 100
        self.available_spots = self.daily_capacity
        
    def step(self):
        self.available_spots = self.daily_capacity

# model initialization
class PopulationModel(mesa.Model):
    def __init__(self, output_csv, shapefile, cdc_excel, sep = ";", seed = None):
        super().__init__(seed = seed)

# read pdf and consider all variables as string except "value" integer
        df = pd.read_csv(output_csv, sep=sep, dtype=str)
        df["value"] = df["value"].astype(int)
        if (df["value"]<0).any():
            raise ValueError("Negative population counts")
        cdc = pd.read_excel(cdc_excel, dtype = {"distretto": str})
        gdf = gpd.read_file(shapefile)
        if gdf.crs is None:
            raise ValueError("Shapefile CRS missing; supply the original .prj file")
        for table in (df,cdc,gdf):
            if table["distretto"].isna().any():
                raise ValueError("Missing distretto identifier")
            table["distretto"] = table["distretto"].astype(str).str.strip()
        gdf = gdf.to_crs("EPSG:4326").dissolve(by="distretto", as_index=False)
        if gdf.geometry.is_empty.any() or gdf.geometry.isna().any() or not gdf.geometry.is_valid.all():
            raise ValueError("Missing, empty or invalid district geometry")
        missing = (set(df.distretto) | set(cdc.distretto)) - set(gdf.distretto)
        if missing:
            raise ValueError(f"Districts absent from shapefile: {sorted(missing)}")
        if cdc.id_cdc.duplicated().any():
            raise ValueError("Duplicate id_cdc")
        self.space = mg.GeoSpace(crs="EPSG:4326")
        self.districts = {}
        for _, row in gdf.iterrows():
            district = DistrictAgent(self, row.geometry, gdf.crs, row.distretto)
            self.districts[district.distretto] = district
            self.space.add_agents(district)
        self.char_cols = [c for c in df.columns if c != "value"]
        for attrs in df.to_dict(orient = "records"):
            count = attrs.pop("value")
            for _ in range(count):
                PersonAgent(self, **attrs)
        for attrs in cdc.to_dict(orient = "records"):
            district = self.districts[attrs["distretto"]]
            facility = CaseComunita(self, district.geometry.representative_point(),gdf.crs, **attrs)
            self.space.add_agents(facility)
        self.datacollector = mesa.DataCollector(model_reporters={
            "N": lambda m: len(
    m.agents_by_type.get(PersonAgent, [])
),

"N_cdc": lambda m: len(
    m.agents_by_type.get(CaseComunita, [])
),

"cross_counts": lambda m: m.cross_counts(),

"total_capacity": lambda m: sum(
    a.daily_capacity
    for a in m.agents_by_type[CaseComunita]
),

"available_spots": lambda m: sum(
    a.available_spots
    for a in m.agents_by_type[CaseComunita]
),

"patients_assisted": lambda m: sum(
    a.daily_capacity - a.available_spots
    for a in m.agents_by_type[CaseComunita]
)
        })
        self.datacollector.collect(self)
        
    def cross_counts(self):
        counts = Counter(tuple(getattr(a,c) for c in self.char_cols)
                         for a in self.agents_by_type.get(PersonAgent, []))
        return {"|".join(f"{c}={v}" for c, v in zip(self.char_cols, profile)): n
                for profile, n in counts.items()}
    
    def district_summary(self, **conditions):
        counts = Counter(
            a.distretto
            for a in self.agents_by_type[PersonAgent]
            if all(
               getattr(a, key) == value
               for key, value in conditions.items()
            )
        )
        
        return gpd.GeoDataFrame([
        {
            "distretto": d.distretto,
            "population": d.population,
            "n_cdc": len(d.cdc),
            "n_selected": counts[d.distretto],
            "geometry": d.geometry
        }
        for d in self.districts.values()
    ], geometry="geometry", crs=self.space.crs)
    
#    def district_summary(self):
#        return gpd.GeoDataFrame([
#            {"distretto": d.distretto, "population": d.population,
#             "n_cdc": len(d.cdc), "geometry": d.geometry}
#            for d in self.districts.values()], geometry = "geometry", crs= self.space.crs)
    
    def step(self):
        for cls in (CaseComunita, PersonAgent, DistrictAgent):
            agents = self.agents_by_type.get(cls)
            if agents is not None:
                agents.shuffle_do("step")
        self.datacollector.collect(self)
        
if __name__ == "__main__":
    model = PopulationModel("output.csv", "distretti_allineato.shp",
                            "CdC_Lazio_distretti_corr.xlsx",sep =";")
    print(model.district_summary().drop(columns="geometry"))
    model_vars = model.datacollector.get_model_vars_dataframe()
    cross_df = pd.DataFrame([
        {"step": step, "profile": profile, "count": count}
        for step, counts in model_vars["cross_counts"].items()
        for profile, count in counts.items()])