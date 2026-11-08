# HDV3-South-America

R scripts and supporting data for the phylogeographic and historical analysis of hepatitis D virus genotype 3 (HDV-3) in South America.

## Repository structure

```text
HDV3-South-America/
├── README.md
├── .gitignore
├── scripts/
│   ├── continuous_phylogeography/
│   │   ├── plot_continuous_phylogeography_genome.R
│   │   ├── plot_continuous_phylogeography_HDAg.R
│   │   ├── plot_wavefront_genome.R
│   │   └── plot_wavefront_HDAg.R
│   ├── discrete_phylogeography/
│   │   ├── plot_discrete_phylogeography_genome.R
│   │   └── plot_discrete_phylogeography_HDAg.R
│   ├── historical_evidence/
│   │   ├── plot_historical_evidence_E1_to_E6.R
│   │   └── plot_first_evidence_by_state.R
│   └── historical_context/
│       ├── plot_DNIT_road_connectivity.R
│       └── plot_population_history.R
├── data/
│   ├── README.md
│   ├── phylogeography/
│   │   ├── HDV3_complete_genome_phylogeography.geojson
│   │   ├── HDV3_HDAg_phylogeography.geojson
│   │   ├── HDV3_genome_discrete_routes.xlsx
│   │   ├── HDV3_HDAg_discrete_routes.xlsx
│   │   ├── HDV3_genome_wavefront_distances.txt
│   │   └── HDV3_HDAg_wavefront_distances.txt
│   ├── historical_evidence/
│   │   ├── HDV3_historical_evidence_geographic.csv
│   │   └── HDV3_first_evidence_by_state_summary.csv
│   ├── historical_context/
│   │   └── HDV3_state_population_timeseries.csv
│   └── infrastructure/
│       ├── roads/
│       │   ├── HDV3_DNIT_road_network_timeseries.csv
│       │   ├── brazil_federal_roads.shp
│       │   ├── brazil_federal_roads.shx
│       │   ├── brazil_federal_roads.dbf
│       │   └── brazil_federal_roads.prj
│       └── waterways/
│           ├── brazil_waterways.shp
│           ├── brazil_waterways.shx
│           ├── brazil_waterways.dbf
│           └── brazil_waterways.prj
└── figures_source/
    ├── historical_evidence/
    │   ├── HDV3_historical_evidence_composite_map.afdesign
    │   └── HDV3_historical_evidence_composite_map.jpg
    └── systematic_review/
        ├── systematic_review_figure.afdesign
        └── systematic_review_figure.jpg
```

## Data sources, copyright and availability

Road and waterway Shapefiles were obtained from the Brazilian **Departamento Nacional de Infraestrutura de Transportes (DNIT)** through its [VGeo platform](https://servicos.dnit.gov.br/vgeo/). Historical road-network measurements were manually extracted and compiled by the research team from official documents in the [DNIT PNV/SNV collection](https://servicos.dnit.gov.br/dnitcloud/index.php/s/oTpPRmYs5AAdiNr). The original sources should be acknowledged, and their applicable reuse conditions should be checked before redistributing third-party geospatial data.

Historical hepatitis D publications were consulted through electronic resources and physical library collections. Materials available only in physical form were scanned for internal consultation and verification. **Publisher PDFs and scanned publications are not distributed in this repository** because of copyright and access restrictions. Where the historical evidence dataset is shared, its `Ref_ID`, author, publication year and title fields identify the cited works.

The corresponding authors may, upon reasonable request, **help researchers identify or locate difficult-to-access historical references**, including by clarifying bibliographic information or suggesting library holdings and lawful access routes. This assistance does not imply permission or a commitment to provide copyrighted full texts or scans. Selected supporting research data may also be considered upon reasonable request, subject to copyright, institutional restrictions and the authors' data-release decisions.

The individual historical evidence maps (E1–E6) were generated in R and assembled into the final composite figure manually using Affinity Designer.
