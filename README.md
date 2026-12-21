# Introduction

Freely available moderate-resolution data from Landsat (at ~30 m resolution) and Sentinel (at ~10 m resolution) allows for large and small scale environmental mapping of land cover classes, which allows for understanding how a natural landscape has changed, and how their change affects wildlife populations. This protocol is designed to provide a complete workflow using existing free and open source tools for land cover mapping using free moderate-resolution data from the initial stage of software installation (and troubleshooting), data querying and data download to creating an accurate land-cover map for a location and its visualisation for publication. This workflow will largely use a little-known optimised command-line program called FORCE (Framework for Operational Radiometric Correction for Environmental monitoring) that has many useful modules for a variety of purposes. The modules radiometric corrections, spectral-temporal metrics for better training data, and machine learning models for classification. This workflow will also incorporate several custom-written R scripts and QGIS in the workflow involving FORCE to create a modelling framework that is solely dependent on free and open access software, thereby making it reproducible. While reproducibility is a requirement for the scientific method, most studies in the field of ecological geospatial analysis are unfortunately un-replicable as they are 1) dependent on memory-hogging GUI-based paid software 2) without any replicable code or proper documentation for methodology. Through this workflow, I aim to change this practice, and help liberate spatial science, a necessity for developing countries like India who simultaneously lack key resources and also face rapid massive environmental damage.

This workflow has been authored by Paul Pop.

This study was carried out under the BIRD lab, ATREE, Bengaluru (PI: Rajkamal Goswami).

This workflow (especially the system-dependent sections such as FORCE
modules) has been tested in 5 different devices with two different
operating systems (OS) and a variety of system specifications:

Desktop running Windows 10 OS (later Windows 11); Dell Precision 3660; 13th Gen Intel® Core™ i9-13900; Base speed: 2.00 GHz; 32 GB RAM; 24 cores; 32 logical processors; GPU = i) Intel® UHD Graphics 770 (Driver version: 32.0.101.6881, Driver date: 04-06-2025, DirectX version: 12 (FL 12.1), Dedicated GPU memory: upto 8.0 GB, GPU Memory: upto 15.8 GB) ii) NVIDIA T1000 8GB (Driver version: 32.0.15.7159, Driver date: 31-12-2024, DirectX version: 12 (FL 12.1), Dedicated GPU memory: upto 8.0 GB, GPU Memory: upto 23.8 GB); greater than 1.5 TB free disk space

Desktop running GNU/Linux OS (Ubuntu 24.04.3 LTS; codename: noble); Dell Precision Tower 5810; Intel® Xeon® E5-1660 v4 × 16; Base speed: 3.2 GHz; 64 GiB RAM; 8 cores; 2 threads per core; 16 logical processors; GPU = NVIDIA Corporation GM206GL [Quadro M2000] (Driver Version: 575.64.03, Dedicated GPU memory: upto 4 GiB); greater than 700 GB free disk space

Laptop running GNU/Linux 6.8.0-149-generic OS x86-64 (Ubuntu 22.04.5 LTS; codename: Jammy Jellyfish); ASUSTeK COMPUTER INC. VivoBook 15_ASUS Laptop X507UAR; Intel® Core™ i3-7020U CPU @2.30GHz × 4; Base (min) speed: 400 MHz; 16 GiB RAM; 2 cores; 2 threads per core; 4 logical processors; GPU = Mesa Intel® HD Graphics 620 (KBL GT2F); greater than 1 TiB free disk space

Laptop running Windows 11 Home OS; 10th Gen Intel® Core™ i5-1035G1 CPU; Base speed: 1.0 (1.19) GHz; 8 GB RAM; 4 cores; 8 logical processors; GPU = i) Intel® UHD Graphics (Driver version: 30.0.101.2079, Driver date: 26-05-2022, DirectX version: 12 (FL 12.1), Dedicated GPU memory: NA, Shared GPU Memory: upto 3.9 GB) ii) NVIDIA GeForce MX130 (Driver version: 32.0.15.7703, Driver date: 28-07-2025, DirectX version: 12 (FL 11.0), Dedicated GPU memory: upto 2.0 GB, GPU Memory: upto 3.9 GB); Less than 1TB free disk space

Laptop running GNU/Linux 6.8.0-62-generic OS (Ubuntu 24.04.2 LTS); Lenovo IdeaPad S340-14IIL; Intel® Core™ i3-1005G1 × 4; Base speed: 775 MHz; 8 GiB RAM; 2 cores; 2 threads per core; 4 logical processors; GPU = Intel® UHD Graphics (ICL GT1); greater than 1.3 TiB free disk space

To post about any issues or changes you would like, post it here: https://github.com/paulvpop/gis-land-cover-mapping/issues

Acknowledgements: Reva Thekkoot (Affiliation at the time of publication: intern, BIRD Lab, ATREE Bengaluru) and Pujan Mehta (Affiliation at the time of publication: Research Associate, Foundation for Ecological Security) provided their help in testing part of this workflow in their systems, and also assisted me during the workshop to teach this workflow that I had conducted on the second day of Student Conference on Conservation Science - Bengaluru 2025 (SCCS-2025; on 23rd September 2025): https://www.sccs-bng.org/workshop-2.html#btnDay1Workshop10 (link no longer functional).

## Sections

[01. Software installation](https://github.com/paulvpop/gis-land-cover-mapping/blob/main/01.%20Software%20installation.md) <br>
[02. Training data collection](https://github.com/paulvpop/gis-land-cover-mapping/blob/main/02.%20Training%20data%20collection.md) <br>
[03. Data querying and download](https://github.com/paulvpop/gis-land-cover-mapping/blob/main/03.%20Data%20querying%20and%20download.md) <br>
[04. Radiometric corrections - theory](https://github.com/paulvpop/gis-land-cover-mapping/blob/main/04.%20Radiometric%20corrections%20-%20theory.md) <br>
[05. Level 2 processing](https://github.com/paulvpop/gis-land-cover-mapping/blob/main/05.%20Level%202%20processing.md) <br>
[06. Level 3 processing](https://github.com/paulvpop/gis-land-cover-mapping/blob/main/06.%20Level%203%20processing.md) <br>
[07. Sampling](https://github.com/paulvpop/gis-land-cover-mapping/blob/main/07.%20Sampling.md) <br>
[08. Model training](https://github.com/paulvpop/gis-land-cover-mapping/blob/main/08.%20Model%20training.md) <br>
[09. Model prediction](https://github.com/paulvpop/gis-land-cover-mapping/blob/main/09.%20Model%20prediction.md) <br>
[10. Classified map visualisation](https://github.com/paulvpop/gis-land-cover-mapping/blob/main/10.%20Classified%20map%20visualisation.md) <br>
[11. Post processing](https://github.com/paulvpop/gis-land-cover-mapping/blob/main/11.%20Post%20processing.md) <br>
[12. Accuracy assessment](https://github.com/paulvpop/gis-land-cover-mapping/blob/main/12.%20Accuracy%20assessment.md) <br>
[13. Integration](https://github.com/paulvpop/gis-land-cover-mapping/blob/main/13.%20Integration.md) <br>
[14. Area estimation](https://github.com/paulvpop/gis-land-cover-mapping/blob/main/14.%20Area%20estimation.md) <br>
[15. Network plot creation](https://github.com/paulvpop/gis-land-cover-mapping/blob/main/15.%20Network%20plot%20creation.md) <br>

*Version 1.0 - last updated 2026-12-21 Last update - added section names*

The PDF for the entire workflow can be found [here](https://github.com/paulvpop/gis-land-cover-mapping/blob/main/Free_and_open_source_end_to_end_land_cover_mapping_manual_PopP.pdf).
