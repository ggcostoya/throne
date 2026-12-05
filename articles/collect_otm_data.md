# Collect and process OTM data

## Overview

In this vignette, we present the other half of the field part of the
`throne` workflow: the collection of **operative temperature model**
(**OTM**) data. To collect these data, we will need to:

1.  Build OTMs.
2.  Program the temperature loggers they contain.
3.  Deploy the OTMs in the field.
4.  Read the measurements they collected.

Here we provide some general guidelines on how to perform each of these
steps so that they integrate well with the `R` workflow of `throne`. The
parts of the workflow covered in this vignette are highlighted below:

![Flow chart of the throne workflow, highlighting the steps covered in
this article](collect_otm_data_files/figure-html/unnamed-chunk-1-1.png)

The part of the `throne` workflow covered in this article: building,
programming and deploying OTMs, and downloading their temperature
recordings. Highlighted boxes are the steps covered in this article;
faded boxes are covered in other articles.

## Building OTMs

An OTM typically has two components: a body and a temperature logger
inside it. The physical properties of the body determine its internal
temperature, which is in turn recorded by the logger. When building an
OTM, the goal is for its body to match the biophysical properties of the
organism of interest as closely as possible, so that the temperature
recorded by the logger closely matches the one the organism would
experience if it were on the exact spot where the OTM is deployed. This
is the concept of **operative temperature**. To that end, the body
should have a similar volume, mass and colour to the organism of
interest, so that conduction, convection and radiative heat transfer are
comparable.

Many techniques have been used over the years to build such bodies. For
instance, in studies of terrestrial ectotherms (for which OTMs are
commonly used), copper pipes were historically considered an accurate
analogue of many organisms. However, in a separate study, we showed that
3D printing can outperform copper pipes at a fraction of the cost. We
therefore strongly recommend 3D printing OTM bodies, as we detail in
[Alujević et
al. 2024](https://www.sciencedirect.com/science/article/pii/S0306456523003030).
As an example, below is one of the OTMs we used in this study:

![One of the operative temperature models (OTMs) used in this study,
deployed on a rock: a 3D-printed lizard body that holds a temperature
logger inside.](images/otm_model.png)

One of the operative temperature models (OTMs) used in this study,
deployed on a rock: a 3D-printed lizard body that holds a temperature
logger inside.

The second component of an OTM is the temperature logger. We recommend
iButton temperature loggers. In this study, we used the [Thermochron
DS1921G-F5#](https://www.embeddeddatasystems.com/Thermochrons-Hygrochron_c_29.html)
from Embedded Data Systems, at about \$50 per unit (down to \$40 per
unit when ordered in bulk). Other models are available at similar
prices, so we leave the choice to the user. Nonetheless, when choosing a
temperature logger, we recommend checking that it has:

1.  **A suitable temperature range**, one that covers the typical range
    of temperatures in the area of interest.
2.  **A high recording accuracy.** For example, a logger that records
    temperature changes in 0.1 °C steps is more accurate than one that
    records them in 1 °C steps.
3.  **A thermal resolution relevant to the study.** For example, a
    logger that only records temperature changes in 10 °C steps would
    not be suitable to study microclimatic variation of a few degrees,
    but one with a resolution of 0.5–1 °C might suffice.
4.  **Enough memory for the sampling frequency needed.** OTMs will
    ideally be deployed in the field for long periods of time, so users
    will need to weigh a sampling frequency high enough to capture the
    thermal fluctuations of the environment against the number of
    readings the logger can store at that frequency.

## Programming temperature loggers

Before an OTM is deployed in the field, the temperature logger inside it
must be programmed. How this is done may depend on the brand and model
of the logger. To program an iButton, three things are needed:

1.  A **reader**, to read and transfer data to and from the iButton.
2.  An **adapter**, to transmit information between the reader and a
    computer.
3.  **Software**, to send instructions to the iButton and retrieve its
    data.

For these, we used the [DS1402D-DR8+ iButton
Reader](https://www.ibuttonlink.com/products/ds1402d-dr8) and the
[DS9490B# USB 1-Wire
Adapter](https://www.ibuttonlink.com/products/ds9490b) by iButtonLink,
and the
[OneWireViewer](https://www.analog.com/en/resources/evaluation-hardware-and-software/1-wire-sdks/download-1wire-ibutton-drivers.html)
software by Analog Devices. Other hardware and software can be used as
long as they achieve the same outcome, but we strongly recommend
**OneWireViewer**, as it is **completely free**. In that spirit, below
is a short step-by-step tutorial on how to program iButtons with it,
which we also show as a `GIF`:

1.  **Download OneWireViewer.** An introductory video on how to get
    started can be found
    [here](https://www.analog.com/en/resources/media-center/videos/6313216031112.html).
    The software is a Java applet, so
    [Java](https://www.java.com/en/download/) must be installed first.
2.  **Connect the adapter to the reader.**
3.  **Plug the reader into a USB port.** When the software is launched
    for the first time, choose a USB port from the drop-down list if
    prompted.
4.  **Insert an iButton into the reader.** If the iButton works, it will
    appear as a device with a serial number in the left panel of the
    software; if it does not show up, it is likely faulty.
5.  **Select the iButton** in the list of devices on the left, and go to
    the “Thermochron” tab.
6.  **Click “Start New Mission”** to start programming the iButton.
7.  **Check “Synchronize Real-time Clock”.** This synchronizes the
    iButton’s internal clock with the clock of the computer used to
    program it.
8.  **Enter the “Sampling Rate”**, in minutes.
9.  **Enter the “Mission Start Delay”**, the time before the first
    sample is collected. Note that it is in *minutes*: for example, a 24
    h delay is 1440 minutes.
10. **Do not “Enable Rollover”**, unless you want old data to be
    overwritten once the memory is full.
11. **Click “OK”.** Within a second or two, “Is Mission Active?” should
    change from “False” to “True”, and “First sample not yet collected”
    should be displayed.
12. **Seal the iButton inside the OTM**, making sure the seal is
    airtight and waterproof. The OTM is now ready to be deployed in the
    field.

![Programming an iButton temperature logger with the OneWireViewer
software, step by step.](images/otm_setup_onewireviewer.gif)

Programming an iButton temperature logger with the OneWireViewer
software, step by step.

Choosing the sampling rate is up to the user and depends on the
iButton’s storage capacity (the number of readings it can hold). Often,
recording temperatures over a long period of time limits the number of
readings per day. In that case, if multiple OTMs are deployed, we
recommend staggering their recordings through the “Mission Start Delay”.
Say that we want to record daily thermal fluctuations over several
months, so that the shortest sampling interval we can afford is 2 h. We
would then split the OTMs into two groups, one with a “Mission Start
Delay” of 1440 minutes and the other of 1500 minutes, so that their
recordings are staggered by 60 minutes.

## Deploying OTMs in the field

Once the OTMs are programmed, the next step is to deploy them in the
field. As a general rule, we recommend deploying as many OTMs as the
budget allows: more OTMs capture more thermal microhabitats, which will
be crucial in the subsequent steps of the `throne` workflow. We also
recommend an **informed rather than random deployment** across the study
area, to minimize the overlap in the information provided by each
logger. To achieve this, we recommend:

1.  **Getting to know the study area**, to identify the main
    microhabitat types to target and their daily temperature
    fluctuations. A key point is the general orientation of the site,
    which determines how the sun hits it.
2.  **Deploying OTMs evenly** across all the microhabitats and surface
    orientations of the site.
3.  **Adding replicates** where possible. If the number of replicates is
    limited, favour the microhabitats that are most represented in the
    study area.

## Reading iButton data

The last step is to recover the OTMs from the field and read the data
collected by the iButtons. Reading is very similar to programming, and
steps 2–4 above are the same. Below is another short tutorial on how to
read and download these data, which we also show as a `GIF`:

1.  **Select the iButton** in the left panel of the software.
2.  **Go to the “Thermochron” tab**, then “Temperatures”.
3.  **Wait for the graph.** The reader takes a second to plot the
    temperatures over time. Once the graph shows up, right-click
    anywhere on it to open a drop-down menu.
4.  **Select “Save Data to `.csv` File”** and save the file to a folder
    on your computer. Keep track of this folder, as it will be the input
    of the `R` functions of the `throne` workflow.

The data remain on the iButton until it is programmed again. Once a new
mission starts, the data of the old one are lost, so we strongly
recommend making sure that all data have been downloaded correctly
before redeploying.

![Downloading the temperatures logged by an iButton with the
OneWireViewer software, step by
step.](images/otm_setup_onewireviewer2.gif)

Downloading the temperatures logged by an iButton with the OneWireViewer
software, step by step.

Although we link to multiple commercial sites throughout this vignette,
we have no financial interest in recommending any particular product to
users of `throne`. The devices and software we list are those that
worked for our purposes and that we know how to use.

Next, we move on to the `R` workflow of `throne`, starting with how to
read and process the `.tif` files obtained via aerial photogrammetry.

- [Previous: Collect and process thermal
  imagery](https://ggcostoya.github.io/throne/articles/collect_n_process_thermal_images.md)
- [Next: Read and process flights
  data](https://ggcostoya.github.io/throne/articles/rnp_flights_data.md)
