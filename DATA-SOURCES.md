# Data sources and licences

* **School information and student demographics** (Ontario Ministry of Education, Ontario Data Catalogue):
  `data/raw/ont-school-demo-info.csv`. Contains information licensed under the
  [Open Government Licence – Ontario](https://www.ontario.ca/page/open-government-licence-ontario).
* **Tourism regions list** (Ontario Data Catalogue): `data/raw/tourism_regions_list.csv`. Contains information licensed
  under the Open Government Licence – Ontario.
* **2021 Census boundary files** (census subdivisions and divisions, cartographic, shapefile): the region and city
  outlines in `app/inst/extdata/geo.gpkg` are adapted from Statistics Canada, 2021 Census Boundary Files, under the
  [Statistics Canada Open Licence](https://www.statcan.gc.ca/en/terms-conditions/open-licence). This does not
  constitute an endorsement by Statistics Canada of this product. To rebuild the data, download them into
  `Stats CAN Boundaries Download/Census Subdivision/` and `Stats CAN Boundaries Download/Census Division/`.
* **Region names** follow [Destination Ontario's regional map](https://destinationontario.com/en-ca/regions).
* **Basemap tiles:** Esri (credited on the map).

The code is under the MIT licence (`app/LICENSE`); the data above keep their own licences.
