# Collect and process thermal images

## Overview

The goal of this vignette is to illustrate the first step of the
`throne` workflow: the acquisition of thermal photogrammetry data. To do
this, we will need to:

1.  Acquire a drone with a mounted IR thermal imaging camera.
2.  Fly the drone to collect thermal images.
3.  Process the thermal images with photogrammetry software to obtain a
    thermal orthomosaic of each flight (a `.tif` file).

Here we provide instructions on how to perform each of these steps, with
links to recommended drones, software and tutorials to complement them.

![Flow chart of the throne workflow, highlighting the steps covered in
this
article](collect_n_process_thermal_images_files/figure-html/unnamed-chunk-1-1.png)

The part of the `throne` workflow covered in this article: flying a
thermal imaging drone and turning its images into thermal orthomosaics
with photogrammetry software. Highlighted boxes are the steps covered in
this article; faded boxes are covered in other articles.

## Acquiring a thermal imaging drone

Unmanned aerial vehicles (UAVs), colloquially known as “drones”, are
rapidly becoming cheaper and more accessible. Drones come in all shapes
and sizes, from first-person view (FPV) miniature racing quadcopters to
large payload-carrying hexacopters. Hobbyists can buy and fly small
drones for recreational purposes for less than \$500 (such as the [DJI
Mini 2 SE](https://www.dji.com/mini-2-se)), while drones used for
commercial (or research) purposes may require higher specifications (up
to \$5,000 or more). For example, more expensive drones typically come
with more accurate on-board geolocation systems (GNSS or RTK modules),
better in-flight stabilization for accurate photography, higher-capacity
batteries, obstacle detection sensors and stronger protection against
the elements (rain, heat, dust, etc.). More importantly, higher-quality
drones are designed to reliably carry expensive camera equipment, such
as high-resolution visual (RGB) cameras for topography models,
near-infrared cameras for mapping vegetation, or infrared cameras (such
as the FLIR cameras developed by Teledyne) to build thermal landscape
models.

When choosing a drone equipped with an infrared camera (a “thermal
drone”), note that the camera is typically paired with a particular
drone model. Different drones have different gimbal (camera) mounting
systems, which means that cameras are rarely interchangeable. Note also
that these thermal cameras are typically as expensive as the drone
itself, if not more. The price of a thermal camera is mostly determined
by its accuracy and resolution, which rarely exceeds 640 × 512 pixels
(considerably lower than RGB cameras). Buying a thermal drone should
therefore be seen as an investment that will last many years for anyone
interested in high-resolution thermal research.

Currently, DJI Enterprise dominates the market, with many drones that
can be equipped with thermal cameras. The [DJI Mavic
3T](https://enterprise.dji.com/mavic-3-enterprise) is the thermal
variant of the commonly used DJI Mavic 3 and costs approximately
\$5,000. At the higher end of the spectrum, for approximately \$9,000,
DJI also sells the [Matrice 30T](https://enterprise.dji.com/matrice-30),
which is much more rugged, has a more accurate on-board positioning
system and higher-resolution cameras, and is overall designed to chart
larger, more remote areas. Finally, there is a fairly large market of
used drones, which can be an option if budget is a concern: in 2024, a
used [DJI Matrice 200 v2](https://www.dji.com/matrice-200-series-v2)
(the model we use, equipped with a [Zenmuse XT2
camera](https://www.dji.com/support/product/zenmuse-xt2)) could be
bought for approximately \$2,000. Overall, how often we intend to use
the drone and the environmental conditions of our field site are key
factors to consider when choosing what to buy. The specifications needed
to accurately survey a study site will largely depend on the spatial
scale at which we wish to predict its thermal landscape.

## Flying drones and collecting thermal imagery

Once you have a drone with a thermal camera, the next step is to fly it
to collect thermal images. Thermal imaging drones usually come with
software to set up missions (i.e., flight plans). In our case, we used
[DJI Pilot](https://www.dji.com/downloads/djiapp/dji-pilot), which comes
with our drone model, together with an online training course on [how to
set up
flights](https://www.youtube.com/playlist?list=PLQMMtJkQxywvYliYTEjdrgv8NTrXARiAblink).
Since each software is different, we won’t provide a tutorial for each;
instead, we give some general guidelines on how to plan missions so that
they work as well as possible with `throne`. Naturally, the details of a
mission will depend on the drone and camera, but standard
mission-planning etiquette applies to collecting data for `throne`:

1.  **Follow local laws and regulations** on flight altitude, airspace
    restrictions and drone registration. Check with local authorities
    what applies in your study area. For example, when flying in U.S.
    airspace, adhere to the [Code of Federal Regulations (CFR) Part
    107](https://www.ecfr.gov/current/title-14/chapter-I/subchapter-F/part-107)
    and fly in Class G airspace unless given explicit permission to fly
    elsewhere. If used for research, the drone might also need to be
    registered for commercial use.
2.  **Keep flights short.** The default flight path (a “zig-zag” line)
    is fine for most purposes. We recommend avoiding long, narrow flight
    paths, which cause banding issues (differences between long “strips”
    of photos), and keeping flight times as short as possible, so that
    all images are collected within a short span and capture the same
    thermal conditions.
3.  **Fly under weather conditions** that are typical of the study
    system.
4.  **Spread flights across days and times of day** to capture as much
    of the daily temperature fluctuations as possible.
5.  **Fly over an area larger than your area of interest** to avoid
    stitching issues at its edges.

The resolution of the thermal camera is another important aspect to
consider when planning a mission. Thermal cameras usually have a much
lower resolution and a smaller field of view than visual (RGB) cameras.
Therefore, make sure that the vertical and horizontal photo overlap is
set high (preferably 90%/90%, i.e., the area covered by each photo
differs by only 10% from the previous one), and fly at a relatively high
altitude (300 ft / 90 m). Of course, this depends on the spatial scale
of the landscape studied and the resolution desired. Regardless, we
strongly encourage building missions around the field of view of the
*thermal* camera rather than the visual one, especially when flying over
rugged terrain; otherwise, we risk running into stitching issues when
processing the photos (see the following sections). It is generally a
good idea to extend the mission area a few meters beyond the boundaries
of the study site to compensate for this difference.

![A thermal photo overlaid on a visual photo taken right after it.
Thermal cameras usually have a smaller field of view than visual
cameras, so each thermal photo covers less ground and flights need a
higher photo overlap.](images/drone_setup_thermal_overlap.png)

A thermal photo overlaid on a visual photo taken right after it. Thermal
cameras usually have a smaller field of view than visual cameras, so
each thermal photo covers less ground and flights need a higher photo
overlap.

### Ground control points

A final, very important factor to consider is the potential geolocation
error of the thermal images. While some of it can be corrected during
processing, deploying **ground control points (GCPs)** is one of the
most common ways to prevent it and accurately georeference flight
missions. GCPs are GPS-tagged landmarks that allow us to pinpoint the
exact location of our field site in our photos, and to properly scale
our spatial models.

We recommend deploying at least three GCPs per field site. Simple
black-and-white square tiles with known, high-accuracy GPS locations
work just fine, but it is crucial that they are deployed **before** any
flights take place, so that they are visible in the photos of every
mission. GCPs should ideally be placed along the borders of the study
site (to properly “frame” the extent of the model), while also capturing
its topographical complexity. For example, when surveying a flat
landscape with a few scattered rocky outcrops, it might be a good idea
to place a few GCPs along the border of the site, a few on flat ground
within it, and a couple on top of the outcrops. This way, multiple
reference points across the landscape minimize the risk of processing
issues later on.

Keep in mind that GCP locations are only as accurate as the GPS unit
used to record them. To minimize georeferencing errors, we therefore
recommend a higher-end handheld GNSS system, such as those developed by
[Trimble](https://geospatial.trimble.com/en/products/hardware/gnss-systems).
For more information on GCPs, PIX4D has a [great
article](https://www.pix4d.com/blog/GCP-accuracy-drone-maps/) on how
they relate to the accuracy of drone maps.

![Three ground control points (GCPs, red squares) in a Pix4Dmapper
mosaic of the study site. GCPs must be visible in the images of every
flight to georeference the flights
accurately.](images/drone_setup_gcp_nadir.png)

Three ground control points (GCPs, red squares) in a Pix4Dmapper mosaic
of the study site. GCPs must be visible in the images of every flight to
georeference the flights accurately.

## Processing thermal imagery data

Once thermal images have been collected across multiple flights, the
next step is to use photogrammetry software to produce *thermal
orthomosaics*, the input of the `R` workflow of `throne`. We can think
of a thermal orthomosaic as an assembled jigsaw puzzle: each piece is a
thermal image taken by the drone, and the software puts them all
together (through a process called photogrammetry) while accounting for
any distortion between images. A thermal orthomosaic therefore combines
all the individual images taken by the drone into a single “snapshot” of
the thermal landscape, ready to use with `throne`.

Plenty of photogrammetry software can produce orthomosaics from drone
imagery, each with its own pros and cons. We use
[PIX4Dmapper](https://www.pix4d.com/product/pix4dmapper-photogrammetry-software/),
but it might not be accessible to everyone.
[OpenDroneMap](https://www.opendronemap.org/) offers a free,
open-source, web-based alternative, which we won’t cover here but might
be a valuable option for some users. PIX4D also has a wealth of
resources online on how to use its software, from loading images to
editing rasters (such as [“how-to”
videos](https://support.pix4d.com/hc/en-us/articles/360032118251-Video-tutorials#PIX4Dmapper)
and
[articles](https://support.pix4d.com/hc/en-us/categories/360001503192)),
which we strongly recommend following. To process thermal images with
PIX4Dmapper, we recommend the following steps:

1.  **Create a project** by clicking “New Project” under “File”.
2.  **Choose where to save it.** Navigate to the folder where the
    project folder should be saved. We recommend saving it in the same
    folder as the flight images, assuming that the images are sorted by
    flight mission.
3.  **Select the images:** all images (RGB **and** thermal) from the
    flight mission, and only those relevant to that specific flight.
4.  **Select the *Thermal Camera* processing template** when prompted.
    It should be visible in the menu after adding and loading the photos
    to the project. For more information, see PIX4D’s article
    [Processing Options Default
    Templates](https://support.pix4d.com/hc/en-us/articles/205319155-Processing-Options-Default-Templates#gsc.tab=0).
5.  **Check the camera model.** Make sure that the “Pixel Size” and
    “Focal Length” values are correct for your camera: on the menu bar,
    click Project \> Image Properties Editor…, then, in the section
    Selected Camera Model, click Edit… For step-by-step instructions on
    how to modify the camera model, see PIX4D’s article [How to use the
    Editing Camera Model
    Options](https://support.pix4d.com/hc/en-us/articles/202560169).
6.  **Raise the processing quality.** Before processing, open
    “Processing Options”, go to “Initial Processing” and set *Keypoints
    Image Scale* to “Full”; then go to “Point Cloud and Mesh” and set
    the point cloud’s *Image Scale* to 1 (original). These settings
    increase the density of keypoints and the resolution of the final
    product, at the cost of processing time. The values can be left
    unchanged, but the quality of the subsequent steps in `R` will be
    affected. If desired, save these settings as a custom template for
    future `throne` projects by clicking “Save Template”.
7.  **Start processing.** If we do not wish to use ground control points
    (or don’t have any), click “Start” on the Processing bar. The
    thermal orthomosaic will be generated during the final step, “3.
    DSM, Orthomosaic and Index”. Processing time depends on the computer
    and the size of the project, but usually takes a couple of hours.
    The resources (GB of RAM and CPU threads) that PIX4Dmapper uses can
    be adjusted under “Processing Options”; by default, it uses **all**
    of the computer’s available resources.

![Creating and starting to process a project in
Pix4Dmapper.](images/drone_setup_pix4D.gif)

Creating and starting to process a project in Pix4Dmapper.

### Using GCPs when processing thermal imagery

If ground control points are used in a PIX4Dmapper project, make sure to
import them before processing. PIX4D has [extensive how-to
guides](https://support.pix4d.com/hc/en-us/articles/202558699-Using-GCPs-PIX4Dmapper)
on this topic, which also apply to generating rasters for `throne`.
Below is some general advice:

- In PIX4Dmapper, the easiest way to import GCPs is to load a `.csv`
  file with their latitude, longitude and altitude in the “GCP/MTP
  Manager”, after the first processing step (“Initial Processing”) has
  been completed. Make sure that the GCPs and the project use the same
  coordinate system.
- Once loaded, the GCPs appear as “pins” in the point cloud, visible in
  the rayCloud viewer.
- Manually match the GCPs with the photos in which they are visible,
  using the rayCloud editor. See the [PIX4D
  documentation](https://support.pix4d.com/hc/en-us/articles/360000276046-How-to-import-and-mark-ground-control-points-GCPs-PIX4Dmapper)
  for more information.
- Then select “Reoptimize” in the “Process” drop-down menu, and continue
  with the second and third processing steps.
- With DJI drones, importing GCP coordinates from a `.csv` file may
  fail. If that is the case, *first* manually create tie points where
  the GCPs appear in multiple photos (with names identical to their
  labels in the `.csv` file), and *then* import the coordinates in the
  “GCP/MTP Manager”. Finish by clicking “Rematch and Optimize” in the
  “Process” drop-down menu.

![Ground control points (GCPs) shown as blue and green markers in the
Pix4D rayCloud editor, once they have been loaded and optimized with the
point cloud.](images/drone_setup_gcp_example.png)

Ground control points (GCPs) shown as blue and green markers in the
Pix4D rayCloud editor, once they have been loaded and optimized with the
point cloud.

### Exporting the thermal orthomosaic

PIX4D automatically creates a subfolder for each processing step inside
the project folder chosen when loading the photos. The final thermal
orthomosaic can be found in the project’s “3_dsm_ortho/2_mosaic”
subfolder, which should contain two `.tif` files. Take the one that is
**not** the visual orthomosaic (i.e., the non-black-and-white image) and
export it to the folder from which it will be read in the `R` workflow
of `throne`.

Although we link to multiple commercial sites throughout this vignette,
we have no financial interest in recommending any particular product to
users of `throne`. The devices and software we list are those that
worked for our purposes and that we know how to use.

Next, we move on to the following step of the workflow: collecting
operative temperature model data.

- [Previous:
  Overview](https://ggcostoya.github.io/throne/articles/overview.md)
- [Next: Collect OTM
  data](https://ggcostoya.github.io/throne/articles/collect_otm_data.md)
