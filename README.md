# ShinyBayes

**ShinyBayes** is an R package including interactive Shiny apps for learning Bayesian statistics. The apps run on the user's own computer.



## Install

You need [R](https://cran.r-project.org) (4.1 or later) and, preferably, [RStudio](https://posit.co/download/rstudio-desktop/). In the R console, run:

```r
install.packages("remotes")
remotes::install_github("jorgetendeiro/ShinyBayes")
```

Then restart RStudio.



## Use

In RStudio, open the **Addins** menu and choose **Open launcher**, or choose an app directly. You can also type in the console:

```r
ShinyBayes::launch()
```

| App | Command |
|---|---|
| Bayesian inference | `ShinyBayes::bayesian_inference()` |
| Beta prior | `ShinyBayes::beta_prior()` |
| Metropolis: island hopping | `ShinyBayes::metropolis_islands()` |
| Metropolis: sampling a posterior | `ShinyBayes::metropolis_general()` |
| Two coins: Metropolis and Gibbs | `ShinyBayes::two_coins()` |

From the launcher, each app opens in a new tab. The apps run in the background, so you can keep using the R console. Close an app's browser tab to stop it. Click **ShinyBayes** at the top left of an app to return to the launcher.

An internet connection is needed to display the formulas.



## Update

To install a more recent version of this package, close any open ShinyBayes tabs, run the follwing command in R

```r
# install.packages("remotes")
remotes::install_github("jorgetendeiro/ShinyBayes")
```

and restart RStudio.



## Running the apps on a web server

If you run a Shiny Server and want to serve these apps, do the following:

1. Install the package for all users of the server (Shiny Server runs as its own user, usually `shiny`):

   ```bash
   sudo su - -c "R -e \"remotes::install_github('jorgetendeiro/ShinyBayes')\""
   ```

2. Write one folder per app and one for the launcher, in the folder that Shiny Server serves (existing `app.R` / `app.r` files are kept as `app.r.bak`):

   ```bash
   sudo R -e "ShinyBayes::web_setup('/srv/shiny-server', prefix = 'IntroBayes', overwrite = TRUE)"
   ```

   This creates `IntroBayes01` to `IntroBayes05` and `IntroBayes` (the launcher).
   Each `app.R` is a single line, for example `ShinyBayes::web_app("bayesian-inference", home = "../IntroBayes/")`.

3. After an update on GitHub, install again (step 1) and restart Shiny Server (assuming a `systemd` server):
   `sudo systemctl restart shiny-server`.
