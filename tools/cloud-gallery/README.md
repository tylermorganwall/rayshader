# Cloud rendering examples

[Review 78 cloud render panels](feedback-gallery/index.html) across seven acquisitions, including the Ozarks billow experiments, matched HRRR/GOES/Sen2Cor scenes, and Hurricane Dorian at 1×, 4×, 8× and 16× extinction. [1×, 2× and 3× fine relief](feedback-gallery/st-louis-relief-amplitude.png) · [Automatic reconstruction and its inputs](feedback-gallery/st-louis-automatic-quartet.png) · [H04, H10 and H12 at the southern cloud bank](feedback-gallery/st-louis-hybrid-detail.png) · [St. Louis core contrast before and after](feedback-gallery/st-louis-cores-before-after.png) · [Matched satellite viewpoints](feedback-gallery/st-louis-satellite-views.png) · [St. Louis broad 3D shape experiments](feedback-gallery/st-louis-broad-shape.png) · [Contact sheets and reproduction instructions](feedback-gallery/README.md)

[Open the nine-render gallery](gallery.png) or [compare the three Gulf Coast inputs in vertical cross-section](gulf-cross-section.png).

[See all nine scenes at sunset](sunset/gallery.png), [compare the original and sunset views side by side](sunset/README.md), or [look toward the horizon from inside the Great Lakes scene](sunset/great-lakes-horizon.png).

The weather examples use the HRRR analysis for 1 June 2024 at 18:00 UTC. The GOES-16 scan began at 18:01 UTC and ended at 18:04 UTC. The map views are 720 × 480 pixels. The map footprint and number of cloud samples vary independently of the image dimensions. [NOAA HRRR archive](https://registry.opendata.aws/noaa-hrrr-pds/) · [NOAA satellite product descriptions](https://www.ncei.noaa.gov/products/goes-terrestrial-weather-abi-glm)

| Full-size render | Map footprint | Cloud grid¹ | Input |
|---|---:|---:|---|
| [Monterey Bay close-up](renders/bay-close.png) | 48 × 36 km | 16 × 12 × 20 | Liquid and ice on nine HRRR pressure levels |
| [Monterey Bay](renders/bay-middle.png) | 144 × 108 km | 48 × 36 × 20 | Same analysis and center |
| [Central California](renders/bay-wide.png) | 432 × 324 km | 144 × 108 × 20 | Same analysis and center |
| [Gulf Coast volume](renders/gulf-volume.png) | 288 × 216 km | 96 × 72 × 64 | Liquid and ice on 21 pressure levels |
| [Gulf Coast pressure slice](renders/gulf-slice.png) | 288 × 216 km | 96 × 72 × 64 | Only 700 hPa, drawn 500 m either side of its local height |
| [Gulf Coast satellite retrieval](renders/gulf-satellite.png) | 288 × 216 km | 96 × 72 × 64 | GOES cloud tops, drawn with an assumed 1.5 km thickness |
| [Big Sur](renders/big-sur.png) | 9 × 6 km | 72 × 53 × 27 | One procedural cumulus over the coastal mountains in the Monterey Bay DEM |
| [Monterey cloud cover](renders/bay-cover.png) | 144 × 108 km | 48 × 36 × 20 | Low cloud cover weights an assumed 300–800 m deck above sea level |
| [Great Lakes](renders/great-lakes.png) | 864 × 576 km | 144 × 96 × 40 | HRRR fields averaged from 3 km to 6 km before vertical interpolation |

¹ Grid dimensions are shown as horizontal width × horizontal depth × altitude. Rayrender takes the array in x, altitude, z order. The Gulf satellite example places the fixed-grid cloud-top retrieval on the HRRR terrain grid using nearest neighbors, without a cloud-parallax correction. The cloud-top product has approximately 10 km spacing at satellite nadir. Pixels without a good retrieval are left transparent. [Original GOES NetCDF](https://noaa-goes16.s3.amazonaws.com/ABI-L2-ACHAC/2024/153/18/OR_ABI-L2-ACHAC-M6_G16_s20241531801153_e20241531803526_c20241531806509.nc)

The three Monterey profile views use the same 3 km horizontal spacing and 100 m altitude spacing. A close crop makes the limits of those 16 × 12 weather cells visible. Compare the middle view with the cloud-cover example to see how a prescribed deck changes the cloud shape. On the Gulf Coast, the camera, terrain, vertical spacing and light are identical across the three inputs. Along the middle grid row, the full model has cloud near the ground, pockets around 4 km, and an upper layer in the east. The 700 hPa sample picks up only a few patches near 3 km. GOES retrieves a high cloud top across the transect.

## Hurricane Dorian over Great Abaco

At 2 p.m. EDT on September 1, 2019, the National Hurricane Center placed Dorian’s eye over Great Abaco in the Bahamas. The overhead view spans 375 km. The oblique view spans 180 km and uses the same cloud volume with illustrative daylight and true vertical scale. [Overhead render](dorian/overhead.png) · [Eyewall close-up](dorian/eyewall.png) · [NHC advisory](https://www.nhc.noaa.gov/archive/2019/al05/al052019.public_a.033.shtml)

NASA’s Aqua satellite photographed the eye five minutes after the model analysis. [Aqua MODIS natural-color image at 18:05 UTC](https://science.nasa.gov/earth/earth-observatory/hurricane-dorian-pounds-the-bahamas-145555/)

The HRRR analysis provides cloud liquid water, cloud ice, and geopotential height on 37 pressure levels from 1000 to 100 hPa. The rendering preserves the native 3 km horizontal grid and samples the vertical profile every 400 m. The minimum 850 hPa height places the model center about 17 km from the reported eye. A west–east section through that center shows a few low clouds beneath a broad opening aloft. [Vertical section](dorian/eye-section.png) · [Render script](dorian.R) · [HRRR field inventory](https://noaa-hrrr-bdp-pds.s3.amazonaws.com/hrrr.20190901/conus/hrrr.t18z.wrfprsf00.grib2.idx)

### Changing opacity

The four overhead views use `rayrender::grid_medium(density_scale = k)` with the same model field, camera, light, exposure and seed. At the original setting (`k = 1`), 1 km of cloud with 1 g/kg of liquid plus ice has a render optical depth of 8. A multiplier of 4 quadruples optical depth in every column. A completely empty voxel stays empty. The figures use 720 × 480 pixels, 32 samples per pixel and a 375 × 250 km footprint. [Compare 0.25×, 1×, 4× and 16× extinction](dorian/opacity-comparison.png)

Within the camera footprint, 7%, 31%, 79% and 98% of HRRR columns respectively block at least 95% of direct overhead light at these settings. Those percentages come from integrating the modeled density vertically. Image brightness also depends on illumination and scattering.

### Combining a 3D model with a 2D satellite scan

The GOES-16 CONUS scan began at 18:01 UTC, just after the model analysis. The comparison shows an aligned HRRR control, a fused volume rendered at the same extinction setting, and the observed red band. The second row magnifies the same 125 km around the eye in all three. Both renders shift the model clouds 17 km to the National Hurricane Center fix. The terrain stays in geographic coordinates. [Compare the renders with the observation](dorian/fusion-comparison.png) · [GOES visible image](dorian/goes-visible.png) · [Fusion code and file IDs](dorian-fusion.R)

- HRRR supplies the vertical profiles. The example resamples them onto a 600 m horizontal grid with 400 m vertical spacing. GOES supplies a daytime 2 km optical-depth retrieval and a 0.5 km visible red band (nominal spacings at nadir). Relative red reflectance distributes each optical-depth value among its sixteen finer pixels, conserving its mean. Using the red band for texture preserves the distinction between observed brightness and retrieved optical depth. [NOAA ABI channels](https://www.nesdis.noaa.gov/our-satellites/currently-flying/goes-east-west/abi-scan-mode-information-and-channel-summary) · [Archived optical depth](https://noaa-goes16.s3.amazonaws.com/ABI-L2-CODC/2019/244/18/OR_ABI-L2-CODC-M6_G16_s20192441801159_e20192441803532_c20192441805502.nc)
- The target column optical depth uses 65% satellite and 35% model wherever the satellite passes quality checks. A lower target thins the model profile proportionately. A higher target adds just the excess in a nominal 1.2 km layer beneath the estimated cloud top. Missing retrievals keep the model profile. The script checks the resulting column sums against the targets. Change `satellite_weight` and `layer_depth_m` in the render script to try other assumptions. [West–east section through both volumes](dorian/fusion-section.png)
- The top estimate matches the 10.3 µm infrared brightness temperature to the storm-area HRRR temperature profile. It also corrects the satellite look angle for elevated clouds when placing them in the volume. Thin cirrus can appear warmer and lower than its true top. The blend weight, assigned thickness and subpixel contrast are visualization choices. The observed image uses the native satellite viewing geometry and a grayscale display stretch. [GOES fixed-grid navigation](https://www.star.nesdis.noaa.gov/atmospheric-composition-training/satellite_data_goes_imager_projection.php)

The fused shield is more continuous, and the eye is smaller. The dark, angular patches inside the rendered eye show a limitation of the quality fallback. Within 12 km of the reported center, 82% of columns received a satellite update. Every fused column there with optical depth below 1 came from the remaining HRRR-only cells. The observation shows low clouds in the eye and finer ripples around it.

For this same storm, Aqua MODIS also offers two 250 m bands. Its separate cloud product includes optical thickness and cloud-top properties at 1 km or 5 km depending on the variable. [MODIS instrument](https://science.nasa.gov/mission/aqua/modis/) · [Aqua cloud retrievals](https://ladsweb.modaps.eosdis.nasa.gov/missions-and-measurements/products/MYD06_L2/)

For a closer view of small clouds over land or coastal water, Sentinel-2 Level-2A includes a 20 m scene-classification mask. Its cloud classes give a fine footprint when an overpass is available. Height and optical depth would come from another source or an explicit assumption. [Copernicus Sentinel-2 product](https://sentinels.copernicus.eu/sentinel-data-access/sentinel-products/sentinel-2-data-products/collection-1-level-2a)

## Scattered cumulus east of Daytona Beach

The same GOES-16 scan and HRRR analysis cover a 42 × 28 km patch of open Atlantic near 29.5° N, 80.0° W. The visible image shows small bright puffs across 12% of the frame. There are 31 complete footprints, with a median equivalent diameter of 1.49 km. Twenty-eight are smaller than the 3 km spacing of the HRRR grid. At 15 footprints the separate 2 km GOES cloud mask also reports cloud. [Compare the observation, model, and fused volume](sparse-cumulus/comparison.png) · [Oblique close-up](sparse-cumulus/oblique.png) · [Individual footprint coordinates and diameters](sparse-cumulus/puffs.csv)

Over this dark water, the script looks for warm infrared pixels (at least 283 K) whose visible reflectance exceeds the scene’s ocean background by 0.055. It retains connected groups of at least three 500 m analysis cells. Objects touching the frame boundary appear in the renders and are excluded from the size statistics if they extend outside the frame. Diameter is the diameter of a circle with the same area. The threshold and pixel spacing affect the count, particularly at the small end. A match requires a native HRRR column within 3 km of the footprint with render optical depth of at least 0.3 below 4 km. None of the 31 meets that criterion. [GOES visible-band file](https://noaa-goes16.s3.amazonaws.com/ABI-L2-CMIPC/2019/244/18/OR_ABI-L2-CMIPC-M6C02_G16_s20192441801159_e20192441803532_c20192441804060.nc) · [HRRR inventory](https://noaa-hrrr-bdp-pds.s3.amazonaws.com/hrrr.20190901/conus/hrrr.t18z.wrfprsf00.grib2.idx)

The fusion uses a nominal 1.4 km height for satellite parallax, an 800 m base and up to 1.1 km of thickness. Local visible contrast shapes each top and its assigned optical depth. Gentle horizontal smoothing rounds the pixel corners, and density tapers vertically. The volume retains the HRRR cloud structure and adds only the extra optical depth needed for each puff. The rendering grid is 150 m horizontally and 100 m vertically. These spacings give smooth silhouettes for the assumed shapes. The original satellite footprints determine the reported areas. [Render and detection code](sparse-cumulus.R)

The optional `--billows` view varies the assumed thickness inside each footprint with fixed-seed noise. It uses the same camera as the smooth oblique view and preserves optical depth in every column. This illustrates the amount of surface detail the renderer can supply beneath the satellite resolution. [Oblique view with illustrative billows](sparse-cumulus/billows.png)

### Sensitivity to detection thresholds

The detector uses quality-filtered C02 red reflectance (0.64 µm, nominal 500 m at nadir) and C13 infrared brightness temperature (10.3 µm, nominal 2 km). Both are sampled onto a 500 m comparison grid at the assumed cloud height. For this scene the 20th-percentile ocean background is 0.0383, so the default contrast increment of 0.055 requires red reflectance above 0.0933. A pixel also needs an IR brightness temperature of at least 283 K. Groups can connect along edges or diagonals. The three-cell minimum gives a footprint of at least 0.75 km² on this grid. The separate 2 km ABI cloud mask provides a cross-check. [Maps of the inputs](sparse-cumulus/detection-inputs.png) · [NOAA ABI channel specifications](https://www.nesdis.noaa.gov/our-satellites/currently-flying/goes-east-west/abi-scan-mode-information-and-channel-summary)

In the comparison sheets, teal shows the detected footprint over the visible observation. The oblique renders use identical camera, lighting and Perlin seeds. Changing the red threshold also changes the brightness excess used to assign thickness and optical depth. Increasing the contrast increment from 0.025 to 0.055 to 0.110 reduces coverage from 26.3% to 12.1% to 3.5%. With the default contrast, a ten-cell minimum retains ten complete puffs covering 9.6%, while a one-cell minimum retains 49 and covers 12.6%. Coverage includes partial objects at the frame edges. Counts include only complete objects. [Visible threshold sweep](sparse-cumulus/visible-thresholds.png) · [Temperature and area sweeps](sparse-cumulus/temperature-size-thresholds.png) · [Measurements](sparse-cumulus/threshold-summary.csv)

### Detecting small clouds over land

The Daytona detector was applied to six 42 × 28 km land scenes from the same 1 September 2019 GOES-16 scan, with the offshore scene as a control. Bright land and warm clouds can both pass the red and infrared tests. A second version estimates the background separately for each pixel from clear looks at the same UTC scan time on August 27, 29 and 31. It takes the median of the available quality-flagged clear looks, then falls back to the original scene background where all three are missing. Both versions use the same 0.055 reflectance increment, 283 K minimum temperature and three-cell minimum patch. [Side-by-side detection maps](land-cumulus/detection-comparison.png) · [Detection script and archived input filenames](land-cumulus.R)

Nacogdoches, Texas, was selected for its visible field of scattered puffs. With the per-pixel background the detector marked 15% of the frame. Among 26 complete footprints, 23 had an equivalent diameter under 3 km and the median was 1.49 km. Nine overlapped a NOAA-cloudy pixel. None lay within 3 km of a native HRRR column with integrated render optical depth of at least 0.3 below 4 km above sea level, the same criterion used offshore. These counts exclude footprints clipped by the frame or valid surface boundary. Coverage includes their visible portions.

Around Orlando, 91% of the area selected by the original detector overlapped the NOAA cloud mask. It recovered 62% of the area that the mask labeled cloudy and that passed the warm infrared test. At White Sands, the original detector also flagged 86% of the area NOAA labeled clear. Using the earlier clear views brought that to zero, but the share of warm, NOAA-cloudy area recovered fell from 94% to 14%. The cold overcast at Ocala produced zero warm puffs with either version. All percentages use valid land cells, or water cells for the Daytona control. The nominal 2 km GOES mask provides a coarse comparison from the same instrument. It cannot resolve individual small puffs reliably. [All seven sites and denominators](land-cumulus/measurements.csv) · [NOAA clear-sky mask](https://www.star.nesdis.noaa.gov/goesr/product_cp_clearskymask.php) · [NASA imagery of the White Sands dunes](https://science.nasa.gov/earth/earth-observatory/new-mexicos-white-sands-151371/)

The paired renders of Nacogdoches, Orlando and White Sands show the contribution of the satellite puff layer over the HRRR terrain. They use the Daytona brightness-to-density mapping and Perlin shape, with the nominal 800 m cloud base measured above local terrain. Ground colors are illustrative. [Compare the six 3D renders](land-cumulus/land-renders.png)

## Cloud over snow and Arctic sea ice

In the North and South Dakota scene from 6 January 2023, Bismarck reported overcast and Watertown reported clear. Their red reflectances were 0.276 and 0.267. At 1.61 µm they were 0.244 and 0.058. Snow grains absorb strongly in this band, while many liquid-water clouds remain reflective. NOAA’s operational GOES mask combines multiple tests and provides four confidence classes. In the 480 × 360 km frame, it flagged 44.6% of valid land with at least 5 cm of modeled snow. The gallery’s original rule flagged zero because all those pixels were colder than its 283 K infrared cutoff. [Comparison maps](winter-clouds/snow-and-cloud.png) · [Snow-area measurements](winter-clouds/measurements.csv) · [NOAA spectral guide](https://www.star.nesdis.noaa.gov/GOES/documents/ABIQuickGuide_DayCloudPhase_Distinction.pdf)

For the nearest reports within 15 minutes of scan midpoint over the same snow-covered land, the GOES mask was cloudy or probably cloudy at 7 of 15 stations reporting broken cloud, overcast or vertical obscuration, and clear or probably clear at all 3 reporting clear. One station with no usable sky category was excluded. Airport sky reports and satellite pixels cover different areas. The operational top at Bismarck was 4.84 km above sea level, while balloon soundings suggested the fog/stratus tops were below roughly 1.2–1.4 km. In the matched Bismarck render, the operational cloud mask and liquid/supercooled phase supply the footprint. The layer has an assumed base 250 m above terrain, 400 m thickness and render optical depth 6. [Compare rendered layers](winter-clouds/winter-stratus.png) · [Airport reports and satellite samples](winter-clouds/airport-check.csv) · [CIMSS case study and soundings](https://cimss.ssec.wisc.edu/satellite-blog/archives/49736)

Near Utqiaġvik, Alaska (71.29° N), the 24 February 2023 Sentinel-2A overpass saw the coast with the sun 9° above the horizon. In a 42 × 28 km cutout, the archived 20 m Sen2Cor scene classification labeled 27% snow/ice, 50% medium-probability cloud, 5% high-probability cloud and 18% thin cirrus. These percentages describe product labels. The airport pixel was snow/ice, while 38% of valid pixels within 1 km were in a cloud class. Fifteen minutes later the airport reported blowing snow, broken cloud at 3,800 ft and overcast at 6,000 ft above ground. The time offset and wide sky view limit a pixel-level accuracy check. The Arctic example uses the archived processing baseline 05.09. [Arctic class counts](winter-clouds/arctic-classes.csv) · [Airport comparison](winter-clouds/arctic-airport.csv) · [Sentinel-2 scene classification](https://sentiwiki.copernicus.eu/web/s2-processing) · [NOAA station archive](https://www.ncei.noaa.gov/products/land-based-station/integrated-surface-database)

## Using operational cloud masks

For regional scenes aligned in time with an HRRR analysis, the GOES ABI Clear Sky Mask supplies the horizontal detection on its nominal 2 km grid. Read the quality flags, keep missing observations as missing, and use categorical nearest-neighbor sampling when changing projections. The Daytona example uses the 2019 baseline GOES-16 mask. NOAA switched GOES-16/17 to its Enterprise Cloud Mask on 29 November 2021. The Enterprise algorithm combines multiple spectral and spatial tests using a Bayesian classifier trained with CALIPSO lidar observations. For polar-orbiting coverage, NASA also distributes the MODIS–VIIRS Continuity Cloud Mask at 750 m at nadir for VIIRS. [NOAA algorithm](https://www.star.nesdis.noaa.gov/goesr/documents/ATBDs/Enterprise/ATBD_Enterprise_Cloud_Mask_v1.2_2020_10_01.pdf) · [GOES archive change](https://www.ospo.noaa.gov/data/messages/2021/11/MSG_20211129_1944.html) · [NASA cloud mask products](https://ladsweb.modaps.eosdis.nasa.gov/missions-and-measurements/science-domain/cloud-mask/)

For detailed individual clouds over land or coastal areas, two available inputs are the 20 m Sentinel-2 Level-2A Sen2Cor scene classification and the 30 m NASA Harmonized Landsat Sentinel-2 (HLS) v2 Fmask QA layer. Sen2Cor distinguishes medium/high probability cloud, thin cirrus and snow/ice. Keep cirrus separate when choosing footprints for a low cloud layer. Match overpass times before combining a fine mask with GOES because individual puffs move. HLS delivers the Fmask 4.7 cloud decision in bit 1. Cloud shadow, snow/ice, and the 150 m adjacency buffer have their own bits and do not by themselves justify adding a cloud. The CMIX intercomparison found that algorithms agreed more readily on opaque clouds than on thin or semitransparent cloud. [CMIX validation study](https://ntrs.nasa.gov/citations/20220006382) · [NASA HLS mask specification](https://hls.gsfc.nasa.gov/algorithms/) · [Sen2Cor class definitions](https://sentiwiki.copernicus.eu/web/s2-processing)

The gallery readers return a georeferenced logical raster, with `TRUE` for detected cloud and `NA` for unavailable data. These are gallery helpers, available by sourcing the file below.

```r
source("tools/cloud-gallery/inputs.R")
cloud = read_gallery_hls_cloud_mask("scene.Fmask.tif")  # HLS v2
# For a GOES ABI analysis, supply the archived ACM NetCDF instead.
cloud = read_gallery_goes_cloud_mask("scene-ACMC.nc")
```

The Daytona `--goes-mask` mode uses the official mask to select columns and the quality-filtered daytime optical-depth retrieval to set their target column extinction. The 500 m visible texture redistributes optical depth within each 2 km parent, conserving its mean. HRRR supplies the existing 3D field. A synthetic marine layer at a nominal 800 m base receives only the positive residual relative to the model below 4 km. Clear or unavailable satellite columns receive no added density. The nominal puff depth and Perlin billows provide shape. This warm marine example assigns a low layer to the scene and does not derive altitude from the binary mask. Over the same 4,704 analysis cells, GOES flagged 29.4% against the earlier rule’s 12.1%. Every flagged cell sampled a usable optical depth. The close-up shows the coarse mask edges. [Footprints and oblique render](sparse-cumulus/goes-mask/comparison.png) · [Counts and optical depths](sparse-cumulus/goes-mask/coverage.csv)

Over western North Dakota at 18:01 UTC on 6 January 2023, Fmask and Sen2Cor processed the same Sentinel-2B exposure. GOES scanned the region at 18:01–18:03 UTC. On common valid coverage, Fmask labeled 2.1% cloudy, Sen2Cor 1.6% (including thin cirrus), and GOES 13.3% (including probably cloudy). The comparison averages the native Sentinel cloud flags onto aligned 120 m cells. GOES is sampled by nearest neighbor at a nominal 1.2 km above sea level for parallax. At 17:56 UTC Dickinson reported mist and an overcast ceiling at 200 ft above ground. All three masks missed cloud at the airport pixel. All three agreed with the clear reports at Bowman and Hettinger. These station checks do not establish a scene-wide accuracy ranking. [Matched classification maps](operational-masks/snow-masks.png) · [Airport reports](operational-masks/airport-check.csv) · [Comparison code](operational-masks.R)

## Using HRRR for structure and satellite imagery for texture

The St. Louis overhead views use the same 312 × 264 grid as the Sentinel-2B red-band image. Each pixel covers 125 × 125 m, with HRRR grid north up. The side-by-side view places the observation between two Fmask-guided renders. The full gallery includes the GOES and Sen2Cor versions. [Compare model and observation](texture-examples/midwest-overhead.png) · [See all overhead variants](texture-examples/midwest-overhead-variants.png)

The GOES edge comparison keeps the original cloud footprint as a baseline. A second render interpolates the binary mask and feathers its outline. Two further renders bend that outline with fixed-seed horizontal Perlin noise, using maximum displacements of 1 km and 2 km. Each keeps the same total cloud-covered area across the scene and leaves missing observations missing. The small bends are illustrative. The Sentinel-2 red band shows which fine structures the satellite actually observed. [Compare the four overhead renders with Sentinel-2](texture-examples/midwest-goes-edges.png) · [Compare the oblique views](texture-examples/midwest-goes-edges-oblique.png)

The 2 km test spans ten 39 × 33 km footprints from nine Sentinel-2 tiles on six dates. Six new tiles extend the original St. Louis, East Texas and North Dakota examples. Their crops were chosen by Sen2Cor cover. A second, non-overlapping Wisconsin crop near Oconomowoc shows a sparse area where both sensors detect cloud. Every comparison uses the same horizontal displacement scales, maximum offset and seed. The Sentinel-2 red panels share a fixed reflectance scale from 0 to 1 with a display exponent of 0.85. [All ten pairs](texture-examples/matched-cover/overview.png) · [Sparse scenes](texture-examples/matched-cover/comparison-1.png) · [Broken cloud](texture-examples/matched-cover/comparison-2.png) · [Dense cloud](texture-examples/matched-cover/comparison-3.png)

Cloud cover is the mean fractional footprint over cells where both masks have data. Edge counts use adjacent 125 m cells on opposite sides of the 50% footprint threshold. The warp preserves total coverage over the valid GOES scene. Its coverage over the smaller jointly valid area can change slightly. The median and quartiles of daytime GOES optical depth use one measurement per native cloudy pixel sampled in the scene, keeping only good retrievals. These measure optical thickness independently of the illustrative opacity used to render the puffs. Sen2Cor contributes medium- and high-probability cloud classes 8 and 9. A difference between the sensors can include thin cirrus, which has a separate Sen2Cor class. [Measurements](texture-examples/matched-cover/summary.csv) · [Coordinates, acquisition times and optical-depth files](matched-cover-scenes.csv) · [Archived masks and red bands](texture-assets.csv)

[Look up into the East Texas sky](texture-examples/sky.png) · [Compare GOES, Fmask and Sen2Cor in East Texas](texture-examples/summer.png) · [South of St. Louis](texture-examples/midwest.png) · [Over snow in North Dakota](texture-examples/snow.png) · [Landsat 8, NOAA-20 VIIRS and Terra MODIS](texture-examples/polar-orbiters.png) · [Combine GOES optical depth with a Sentinel footprint](texture-examples/joint.png)

Each 19 km oblique view samples a 39 × 33 km HRRR volume on a 125 m horizontal and 100 m vertical grid. The model supplies terrain and cloud water plus ice from pressure levels. The comparison displays the lowest 4 km above ground at true vertical scale. The time, camera, light and seed match within each comparison. The ground colors and extinction coefficient are illustrative. The skyward views use the same East Texas midday volume under an evening Prague sky for 1 June 2024 at 7:58 p.m. CDT.

**Texturing existing cloud.** The control interpolates the model mixing ratio onto the render grid. At each height, Perlin noise varies the density at horizontal scales of 1.5 km and 480 m. With a satellite input, the cloud footprint gives additional weight to detected subpixels. The code normalizes these weights within each 3 km cell at each height, holding the control's layer mean fixed. Subpixels with missing observations retain the control density. This preserves the smooth control's vertical profile averaged over the coarse cell. In the East Texas view, HRRR has effectively zero cloud in the displayed layer. Every texture-only alternative there renders identically to the control.

**Adding clouds the model missed.** A separate set of images adds column extinction where an observed footprint calls for more cloud than is already in the textured column. The model supplies a density-weighted height when its column optical-depth proxy exceeds 0.15. Elsewhere, the assumed base is 950 m above ground in the East Texas, St. Louis and Landsat cases, 900 m in the VIIRS and MODIS cases, and 250 m over snow. The nominal thickness is 900 m in the warm scenes and 450 m over snow. Local cloud fraction rounds the edges and fixed Perlin noise varies height within the footprint. The script checks both the integrated addition and the absence of additions in clear or unknown columns. A footprint can also belong to a higher cloud or to a second layer. Identifying the correct deck requires additional cloud-height, phase or weather observations.

**Combining two satellites.** The East Texas joint render uses Sen2Cor for the fine footprint, the contemporaneous GOES daytime optical-depth retrieval for its strength, and HRRR for the existing volume. The standalone mask examples assign a nominal optical depth of 6 to a fully flagged column. The joint example treats a good GOES retrieval as representative of the cloudy part of a pixel and adds density only where both instruments support cloud. This makes it conservative about small clouds missed by GOES. In the comparison, Fmask and Sen2Cor classify the same Sentinel-2B exposure. They are two interpretations of one observation. The Landsat 8 example uses a separate OLI acquisition. [HLS QA](https://hls.gsfc.nasa.gov/algorithms/) · [Sentinel-2 classification](https://sentiwiki.copernicus.eu/web/s2-processing)

The North Dakota example uses the same 6 January 2023 exposure as the airport and snow comparison above, cropped to 39 × 33 km. The VIIRS example reads the NOAA-20 Enterprise Cloud Mask from the native swath, including geolocation and quality flags. The MODIS example uses the liquid-water class from the NASA Terra daytime optical-properties product. GIBS renders fill and clear pixels transparent in this layer, so they receive no satellite update. One daytime Terra cloud-product granule covers this camera location on 1 June 2024, from 16:20 to 16:25 UTC. Each polar-orbiting input is paired with its own HRRR hour. Their scenes illustrate available texture and do not constitute a sensor accuracy comparison. [NOAA VIIRS archive](https://registry.opendata.aws/noaa-jpss/) · [NASA MODIS cloud properties](https://atmosphere-imager.gsfc.nasa.gov/products/cloud) · [GIBS phase legend](https://gibs.earthdata.nasa.gov/colormaps/v1.3/MODIS_Cloud_Phase_Optical_Properties.xml)

[Render script](texture-examples.R) · [Input readers](texture-inputs.R) · [Satellite assets](texture-assets.csv) · [Coordinates and analysis hours](texture-scenes.csv)

## Reproduce a scene

Run from the repository root with rayshader, rayrender (including `grid_medium()` and `cloud()`), terra with GRIB/NetCDF support, curl, png, ragg and ambient installed.

```sh
Rscript tools/cloud-gallery/render.R
Rscript tools/cloud-gallery/render.R gulf-volume gulf-slice gulf-satellite
Rscript tools/cloud-gallery/render.R big-sur
Rscript tools/cloud-gallery/render.R --sunset
Rscript tools/cloud-gallery/render.R --sunset great-lakes
Rscript tools/cloud-gallery/dorian.R
Rscript tools/cloud-gallery/dorian.R --opacity
Rscript tools/cloud-gallery/dorian.R --fusion
Rscript tools/cloud-gallery/dorian-comparisons.R
Rscript tools/cloud-gallery/sparse-cumulus.R
Rscript tools/cloud-gallery/sparse-cumulus.R --billows
Rscript tools/cloud-gallery/sparse-cumulus.R --goes-mask
Rscript tools/cloud-gallery/sparse-comparison.R
Rscript tools/cloud-gallery/sparse-thresholds.R
Rscript tools/cloud-gallery/land-cumulus.R
Rscript tools/cloud-gallery/winter-clouds.R
Rscript tools/cloud-gallery/operational-masks.R
for scene in summer midwest snow landsat viirs modis; do
  Rscript tools/cloud-gallery/texture-examples.R "$scene"
done
Rscript tools/cloud-gallery/texture-examples.R summer --sky
Rscript tools/cloud-gallery/texture-comparisons.R
Rscript tools/cloud-gallery/texture-examples.R midwest --overhead
Rscript tools/cloud-gallery/texture-comparisons.R --overhead
Rscript tools/cloud-gallery/texture-examples.R midwest --goes-edges --overhead
Rscript tools/cloud-gallery/texture-examples.R midwest --goes-edges
Rscript tools/cloud-gallery/texture-comparisons.R --goes-edges
for scene in snow bienville arkadelphia oconomowoc summer ozarks wisconsin arkansas midwest illinois; do
  Rscript tools/cloud-gallery/texture-examples.R "$scene" --matched-cover
done
Rscript tools/cloud-gallery/texture-comparisons.R --matched-cover
```

The first command produces all nine images. The second also rebuilds the Gulf cross-section. NOAA downloads are cached under the user's rayshader cache directory. Set `RAYSHADER_CLOUD_CACHE` to choose another directory. The Big Sur example uses the packaged DEM and a fixed cloud seed and can run offline.

Sunset mode requires rayshader and rayrender with native `sky_light()` support, skymodelr and its full-altitude Prague sky data. Install the coefficients once with `skymodelr::download_sky_data(sea_level = FALSE)`. Selecting Great Lakes also renders two 960 × 540 perspectives, from 3.15 km and 9.75 km above sea level.

The [scene settings](scenes.csv) give each center, footprint, vertical spacing and exaggeration. The [render script](render.R) shows the input-specific conversions and the `render_highquality(scene_elements = cloud)` call. The [weather reader](inputs.R) fetches individual GRIB messages and interpolates cloud water and ice using each column's geopotential heights. These render densities are calibrated for visualization. The modeled profiles use mixing ratio in g/kg, and the satellite and cover examples use assumed densities.

## Ozarks cloud-top texture

The original GOES mask covers the entire 39 × 33 km Ozarks view. The comparison
uses the same footprint, integrated optical depth, terrain, camera and light in
all three renders. The image-guided version uses a 30 m Sentinel-2 HLS red band
with a Sen2Cor cloud-interior mask. Its 3 km windows guide the simulated relief.
[Compare the renders](texture-examples/matched-cover/ozarks/billows/comparison.png)
and [see the measured texture maps](texture-examples/matched-cover/ozarks/billows/measured-windows.png).
The short-lag exponent is estimated from the slope of the second-order
structure function within each cloudy window.
[Structure-function method](https://doi.org/10.1029/2011JA017283).

Run from the repository root with the gallery cache configured as above.

```sh
Rscript tools/cloud-gallery/texture-examples.R ozarks --matched-cover --billow-comparison
Rscript tools/cloud-gallery/billow-analysis.R
```

The analysis also measures individual bright crests on a 60 m grid. It selects
local maxima in a 5 × 5 neighborhood where the 3 × 3 mean reflectance exceeds
the 11 × 11 cloudy background by at least 15%. Fully cloudy foreground and at
least 70% cloudy background are required. Width is the mean of the horizontal
and vertical full widths at half local prominence. An unresolved crossing on
any ray leaves the width missing. These widths depend on the detection scale.
[Per-crest measurements](texture-examples/matched-cover/ozarks/billows/bright-crests.csv) ·
[Window statistics for three scenes](texture-examples/matched-cover/ozarks/billows/image-texture-ranges.csv) ·
[Generated relief by mode](texture-examples/matched-cover/ozarks/billows/relief-by-mode.csv)

## Datetime-only field review

The [review gallery](datetime-validation/index.html) embeds all images and works offline. Each render is paired with the measured GOES visible-color composite or thermal infrared image. Open a pair to switch bands, compare the original cloud mask and HRRR profile, and access the NOAA NetCDF files. Flags and notes save in the current browser. **Export review** saves a JSON file with the scene IDs, acquisition times, source reports and annotations. Attach that file to the review conversation. **Import review** restores its entries in another browser.

The [sampling manifest](datetime-validation/scenes.csv) fixes the coordinates, solar periods and map widths before any weather lookup. To reproduce the gallery, run the commands below from the repository root. The sampler regenerates the same manifest with seed 726118. Set `CLOUD_VALIDATION_CACHE` to reuse a chosen terrain and NOAA archive cache. The render script processes one scene at a time using eight cores, 32 samples per pixel, a maximum path depth of 600, and Russian roulette from interaction 20. It also accepts individual scene IDs. Set `CLOUD_RENDER_CORES` to choose a different thread count.

```sh
Rscript tools/cloud-gallery/validation-sample.R
Rscript tools/cloud-gallery/validation-terrain.R
Rscript tools/cloud-gallery/validation-render.R --strict
Rscript tools/cloud-gallery/validation-imagery.R
Rscript tools/cloud-gallery/validation-review.R
Rscript tools/cloud-gallery/validation-build.R
```

Open C02 to compare the original Ecuador image with the revised volume, the mask of accepted optical-depth retrievals, and the actual GOES color image. The gallery uses a fixed linear exposure. To set it, a white diffuse surface was rendered under the same 78° Ecuador sun and sky settings. At ISO 1.82 its linear RGB was 1.06, 0.99, 0.88. This exposure is shared across all times and regions.

S02 compares the previous stepped cloud-top field with the new transition at partially observed GOES height pixels. L04 and L06 include maps of edge taper, red-band guidance, fitted top height and integrated optical depth. C03 includes an additional 144 km view at the same time and center. Run `Rscript tools/cloud-gallery/validation-review.R` before the gallery build to regenerate these diagnostics.

The [optical-depth comparison](datetime-validation/optical-depth-comparison.png) pairs the previous DQF = 0 rule with the current default, which uses every finite, nonnegative COD value. S06, L06, S02, C03 and C02 also show the result of accepting good and degraded retrievals in the gallery. The comparison uses the flag definitions from these 2024 files. If two rules accept the same cells across the full reconstructed volume, the gallery reuses their common image. The original review cards and their source reports use the previous rule. The `--all-optical-depths` gallery command calls the package default and writes the comparison panel.

```sh
Rscript tools/cloud-gallery/validation-quality-diagnostics.R
Rscript tools/cloud-gallery/validation-render.R --all-optical-depths S06 L06 S02 C03 C02
Rscript tools/cloud-gallery/validation-render.R --good-degraded L06
Rscript tools/cloud-gallery/validation-build.R
```

### GOES time series

The [cloud animations](datetime-validation/time-series/index.html) pair the ray-traced South Atlantic, Ecuador coast, and Patagonia scenes with 13 consecutive GOES-16 full-disk observations apiece. Each frame calls `render_clouds()` for its scan, using the cloud mask, cloud-top height, red reflectance, and all finite, nonnegative optical depths. All three locations are outside HRRR coverage. Within a loop the terrain, map extent, camera orientation, billow seed, and exposure stay fixed. Sun position follows the scan midpoint. In the satellite-perspective series, the central frame is the original all-depths render. Select **GOES visible + optical depth** to inspect the two satellite fields at the same playback position. The [scan manifest](datetime-validation/time-series/scans.csv) records the times in UTC and links to the NOAA files for the visible bands and optical depth.

The **Ground level** view uses a fixed perspective camera 2 m above the nearest terrain vertex or the ocean surface. The three [observer positions and bearings](datetime-validation/time-series/observers.csv) are specified in metres east and north of each scene center. A wide field of view includes the horizon and the cloud undersides. The sun follows the observer’s location and each scan’s midpoint. The reconstructions use the same input volumes as the satellite views. Near-ground atmosphere is rendered with a 65 km visibility setting. Each frame is a separate ten-minute observation, and the shape of the cloud base is inferred from the available satellite data.

To regenerate the loops, run the following after preparing the datetime validation terrain and imagery. The scripts share `CLOUD_VALIDATION_CACHE`. The renderer resumes from completed PNGs in the cache’s `time-series` directory and accepts scene IDs after `--time-series`. Set `GDAL_TRANSLATE` to a GDAL executable with HDF5 and HTTPS range-read support. The encoder uses Pillow and FFmpeg with H.264 and VP9 support.

```sh
Rscript tools/cloud-gallery/validation-time-series.R
python3 tools/cloud-gallery/validation-time-series.py
Rscript tools/cloud-gallery/validation-render.R --time-series
python3 tools/cloud-gallery/validation-time-series.py --renders
Rscript tools/cloud-gallery/validation-render.R --ground
python3 tools/cloud-gallery/validation-time-series.py --ground
```

### GOES resolution, finer masks and cirrus

Open the [standalone gallery](goes-resolution/index.html) locally. Select **Near nadir** to see the finest GOES C02 sampling in the set. E01 and E02 share the same centre and scan and span 48 and 180 km respectively. **Ocean trial** compares the defaults with a fractional mask made from the same C02 scene. **Previous fit** compares the two overcast scenes with their archived renders. Click any image to choose two layers independently. Export notes as JSON to preserve a review across browsers.

The [ocean trial](goes-resolution/ocean.jpg) uses `cloud_source` with the default fractional interpretation. A cubic smoothstep between reflectances of 0.095 and 0.25 was chosen from this scan's dark water background and the brighter puffs in the small crop. Both crops use the same thresholds. This experiment assumes dark ocean and near-nadir viewing. Sun glint, land and snow can produce misleading results.

In E03 the median retrieved cloud top is about 555 m above sea level across the padded reconstruction grid. The **Low base** trial moves the nominal layer from 1,000–2,000 m to 100–1,100 m while retaining the same thickness, GOES products, camera, sun and seed. The lower base is a hypothesis. GOES does not measure it here.

The 17 dated examples use the public `render_clouds(datetime = ...)` defaults. Ground spacing is the projected length of each native scan-axis step at the map centre. The map crop excludes the margin used to render clouds that extend across the edges. Each source report gives the contributing products and times for the full reconstruction. The C04 channel and cloud-top phase are additional gallery diagnostics. The fraction with ice at cloud top and optical depth in (0, 1] is a screening statistic. It cannot identify all cirrus or separate layers in a column.

The four 40 km Sentinel-2 scenes use a fixed overhead view and a flat surface. Cu1 and Sc1 retain automatic GOES and HRRR. Compare the 20 m scene classification alone with the same mask plus a co-registered 10 m red band. The source resolution exceeds the horizontal volume resolution. Ci1 and Ci2 isolate Sen2Cor class 10 by disabling the archives. The uniform control uses a peak optical depth of 1 with no taper or red guidance. The other positive settings use a tapered 9–10 km layer with red guidance where available. Both the height and peak optical depth are rendering choices.

To rebuild, first prepare the datetime validation terrain, imagery and observations described above. Keep the archived C04 and S03 all-depths images in `datetime-validation/images` for the previous fit. Set `CLOUD_VALIDATION_CACHE` to the same cache and `CLOUD_STUDY_DIR` to the folder containing `Cloud_study.zip` and `Red_and_masks.zip` (default `~/Downloads`). Run from the package root using a current Node.js installation.

```sh
export CLOUD_RENDER_CORES=8
Rscript tools/cloud-gallery/resolution-sources.R
Rscript tools/cloud-gallery/resolution-audit.R
Rscript tools/cloud-gallery/resolution-phase.R
Rscript tools/cloud-gallery/resolution-heights.R
Rscript tools/cloud-gallery/validation-render.R C02 C03 C05 C06 L04 L05 L06 S01 S02 S04 S06
CLOUD_COMPARISON_DIR=tools/cloud-gallery/goes-resolution Rscript tools/cloud-gallery/validation-render.R L01 C04 S03 E01 E02 E03
CLOUD_COMPARISON_DIR=tools/cloud-gallery/goes-resolution Rscript tools/cloud-gallery/validation-render.R --ocean E01 E02
CLOUD_COMPARISON_DIR=tools/cloud-gallery/goes-resolution Rscript tools/cloud-gallery/validation-render.R --low-base E03
Rscript tools/cloud-gallery/resolution-detail.R
Rscript tools/cloud-gallery/resolution-masks.R
Rscript tools/cloud-gallery/resolution-sheet.R
Rscript tools/cloud-gallery/resolution-check.R
node tools/cloud-gallery/resolution-build.cjs
```

The optional [structure check](goes-resolution/structure.csv) compares block-averaged image luminance with the displayed red band using 40 blocks across each image. It records Pearson correlation and the standard deviation of rendered block means. Treat it as a check on broad spatial patterns within a scene. Terrain, shadows, solar angle and display curves affect the values, and the red band can also be a fitting input.

### Ground views of cirrus, C02 and Pacific breaks

Open [Clouds from below](ground-comparisons/index.html) locally. Click a frame to compare any two settings with a slider. Open **Satellite imagery and sources** for an overhead reference with the observer marked. Each view can be flagged or annotated. Exporting the notes saves one JSON file for all three tabs.

* [Cirrus](ground-comparisons/cirrus.jpg) isolates the Sentinel-2 scenes from the preceding gallery. Two Lake Erie views and one North Sea view use nominal class 10 optical depths of 0, 0.35 and 1. The positive settings put the same red-guided layer at 9–10 km. Classes 8 and 9 remain enabled. When class 10 is enabled, the lower layer also excludes those pixels from its enclosed-gap treatment. The 40 km scene is sampled at about 78 m horizontally, so fine streaks in the 10 m red image can disappear. The layer height and thickness are assumptions.
* [GOES C02](ground-comparisons/red.jpg) holds the scene, input scan, sun, camera, exposure and seed fixed within each pair. The control suppresses the red guidance inside the reconstruction. S03 and C04 have no clear reference area, so the comparison isolates the relative contrast added for overcast skies. Both use HRRR. In the Ecuador and Pacific scenes, removing C02 also disables its contribution to estimates of missing optical depth.
* [Pacific breaks](ground-comparisons/pacific.jpg) includes the same observer at two reconstruction scales and another under a nearly solid deck. **Fractional mask** uses the dark-ocean test from the overhead gallery. **Softened depth** uses the standard cloud mask and red guidance. The trial divides Gaussian-weighted column depth by Gaussian-weighted shape (cover, edge taper and red contrast), then multiplies by local shape. The Gaussian standard deviation is 700 m. Each connected cloud regains its original total depth. This relaxes the separate budgets for individual native cells. The experiment only runs on these GOES-only scenes and leaves package defaults unchanged.

The [paired ocean trial](ground-comparisons/ocean.jpg) compares current C02, the fractional mask and the same mask with softened optical depth. The last two panels use identical coverage. Both use a reflectance calibration specific to dark water in this scan.

The **Brightness differences** panels show signed changes in displayed luma after averaging each 8 × 8 block. They use a common scale across scenes and include residual sampling noise. These display values depend on tone mapping and exposure.

The **Local depth maps** cover 16 × 12 km centred on the observer at both zooms. The first two maps show the reconstruction inputs after sampling, including the fallback for missing depth. The next two vertically integrate the actual scattering volumes. The counts in the diagnostic files use unique native depth pixels intersecting cloudy columns across the padded volume. The audit reads the original COD and DQF variables separately to distinguish zero from missing data. Flags 6 and 14 mean clear conditions and missing or bad inputs respectively for this daytime file. The all-finite rule retains both.

After preparing the preceding gallery, reuse its cache and source archives. Each final render uses eight cores, 32 samples per pixel and a maximum path depth of 600. The sky uses the observer location and acquisition time. The camera is two metres above the surface. Atmospheric visibility is fixed at 65 km. The ocean and land surfaces are illustrative. The display gain is constant within each comparison. Use `--preview` for smaller tests in the cache and `--redo` to replace completed outputs.

```sh
Rscript tools/cloud-gallery/ground-clouds.R
Rscript tools/cloud-gallery/ground-diagnostics.R
Rscript tools/cloud-gallery/ground-differences.R
Rscript tools/cloud-gallery/ground-sheet.R
node tools/cloud-gallery/ground-build.cjs
```

### Fifty skies

[Open the offline viewer](sky-survey/index.html) · [Ground views](sky-survey/skies.jpg) · [Run data](sky-survey/results.csv)

Run `Rscript tools/cloud-gallery/survey.R` from the rayshader root with the current development packages installed. It regenerates the same 50 observers, caches terrain and archive files, resumes missing renders, and embeds the previews in a single HTML file. Use `Rscript tools/cloud-gallery/survey.R --redo G03 G05` to replace selected sites. Set `CLOUD_VALIDATION_CACHE` to reuse an existing terrain and weather cache. A fresh run needs network access to the NOAA, Natural Earth and Terrarium archives. The viewer only needs the HTML file.

Each observer has a seeded displacement from a regional anchor and a predetermined bearing and pitch. The sample includes five map widths on each of ten dates in 2024. It is a visual check of the default pipeline with shared weather files, not a representative estimate of forecast accuracy or uncached download speed. The only cloud argument is `datetime`. The viewer shows the actual GOES midpoint, HRRR analysis time, camera direction, source contributions and timings. Select a scene to flag an issue or write a note. Export notes as JSON before moving the viewer or switching browsers.
