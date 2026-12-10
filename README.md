<div align="center">

```
 ____  _____ _____ ____   ___    _     _____ _   _ ____
 |  _ \| ____|_   _|  _ \ / _ \  | |   | ____| \ | / ___|
 | |_) |  _|   | | | |_) | | | | | |   |  _| |  \| \___ \
  |  _ <| |___  | | |  _ <| |_| | | |___| |___| |\  |___) |
 |_| \_\_____| |_| |_| \_\\___/  |_____|_____|_| \_|____/
```

### An editorial-style photo filter studio, built entirely in R Shiny.

**21 analog looks · a density dial from the opposite effect to double strength · stackable layers · crop · background removal · 5 themes · liquid-glass interface · full-resolution export**

<br>

[![Live Demo](https://img.shields.io/badge/%E2%96%B6%20LIVE%20DEMO-parmar.shinyapps.io%2Fretro--lens-e8c872?style=for-the-badge&labelColor=1e2327)](https://parmar.shinyapps.io/retro-lens/)

![R](https://img.shields.io/badge/R-%E2%89%A5%204.1-276DC3?style=flat-square&logo=r&logoColor=white)
![Shiny](https://img.shields.io/badge/Shiny-app-blue?style=flat-square)
![magick](https://img.shields.io/badge/magick-ImageMagick-8A2BE2?style=flat-square)
![Single file](https://img.shields.io/badge/single--file-app.R-success?style=flat-square)
![Filters](https://img.shields.io/badge/looks-21-orange?style=flat-square)
![Themes](https://img.shields.io/badge/themes-5-ff844d?style=flat-square)
![License](https://img.shields.io/badge/license-MIT-lightgrey?style=flat-square)

<br>

**[Try it live](https://parmar.shinyapps.io/retro-lens/)** · **[Features](#features)** · **[Themes](#themes)** · **[Run locally](#run-it-locally)** · **[The 21 looks](#the-21-looks)** · **[Shortcuts](#keyboard-shortcuts-and-search)** · **[Publish](#publish-and-update-on-shinyappsio)** · **[How it works](#how-it-works)**

</div>

---

## Preview

<p align="center">
  <img src="assets/hero.jpg" alt="Retro Lens landing page in the Dark theme" width="92%">
</p>

<p align="center">
  <img src="assets/themes.jpg" alt="The five themes: Dark, Light, Buttermilk, Tangy Orange and Beige Cream, plus the Themes menu" width="92%">
</p>

<p align="center">
  <img src="assets/studio.jpg" alt="The Studio with a filter applied" width="46%">
  <img src="assets/split.jpg" alt="Split view comparing the original and the filtered photo" width="46%">
</p>

<p align="center">
  <img src="assets/archive.jpg" alt="The Archives: a grid of all 21 looks" width="46%">
  <img src="assets/process.jpg" alt="The process section" width="46%">
</p>

<p align="center">
  <img src="assets/glass-menu.jpg" alt="The Liquid glass menu" width="34%">
</p>

---

## What is Retro Lens?

Upload a photo, pick one of 21 analog-inspired looks, and dial the strength anywhere from the **opposite effect, through the untouched original, up to double strength**. Compare with the original using a draggable split divider, stack more than one look, crop, cut the background out, and export the result at full resolution.

Everything lives in **one `app.R`**. The artwork, fonts, start-up video, sample photos and the background-removal model are all embedded in that file, so there is no `www/` folder and nothing else to carry around. Copy one file, run it, and you are in the studio.

---

## Features

| | Feature | Details |
|---|---|---|
| 🎨 | **21 looks** | Sepia, Noir, Cyanotype, Emboss, Pixelate and more. [Full list below](#the-21-looks). |
| 🎚️ | **Density slider (-100% to +100%)** | 0% is the look's normal strength. Positive values push it further, up to double at +100%. Negative values move toward the opposite effect, and -50% is exactly the unfiltered photo. A number box next to the slider takes typed values. |
| 🧱 | **Stackable layers** | **+ Add as layer** keeps the current look and lets you stack another on top. Up to 6 layers plus the main look, each with its own density. |
| ↩️ | **Undo / redo** | Up to 60 steps. `Ctrl/Cmd + Z`, `Ctrl/Cmd + Y` (or `Ctrl/Cmd + Shift + Z`). |
| ✂️ | **Aspect-ratio crop** | 12 presets (Free, Original, 1:1, 4:3, 3:2, 5:4, 16:9, 21:9, 3:4, 2:3, 4:5, 9:16) and **Swap orientation**. Pick a shape, drag the frame, press Apply. |
| 🫥 | **Remove background** | Cuts the subject out and makes the background transparent, right in your browser (U2-Net-P model). Keep the result as PNG or WebP. |
| 🔗 | **Share links** | **Copy share link** gives a URL that carries your look (filter, density, layers, rotation, flip, crop). It carries the look, not the photo. |
| 💾 | **Saved looks** | **Save look** stores a named look in your browser. Click its chip to apply it, `×` to delete it. |
| 🪟 | **Three view modes** | **Filtered**, **Split** (draggable divider) and **Original**. Press and hold the photo, or hold `C`, to peek at the original. |
| 🛠️ | **Photo tools** | Rotate 90°, Flip, Reset, and **Expand** (fullscreen preview). |
| 📥 | **Flexible loading** | Drag and drop anywhere on the page, paste from the clipboard, or browse. PNG, JPG and WebP are accepted, detected by content rather than by file name. |
| 🗂️ | **Filter archive** | A bento grid of all 21 looks. Tiles show samples first and re-render on your own photo once you upload one. A small dock follows you down the page and takes you back to the preview. |
| 📤 | **Full-resolution export** | Download as **PNG, JPG or WebP**. The on-screen preview is a 1400 px working copy, but the download is rendered from the full-size photo (up to the [size caps](#size-limits)). |
| 🔎 | **Search palette** | Press `/` or `Ctrl/Cmd + K` to jump to a section, run an action, pick a look or a theme, or flip a glass option. |
| ⌨️ | **Keyboard-first** | Shortcuts for looks, density, view mode, reset and fullscreen. [See the table](#keyboard-shortcuts-and-search). |
| 🌗 | **5 themes** | Dark, Light, Buttermilk, Tangy Orange and Beige Cream. [Details](#themes). |
| 🫧 | **Liquid glass** | An optional see-through interface with pointer shine, a clarity slider and a reduce-effects mode. [Details](#liquid-glass). |
| 🎬 | **Start-up screen** | A black screen with a short looping video while the page loads. |

---

## Themes

Open the menu (the three lines at the top right), choose **Themes**, and pick one. The choice is remembered in your browser.

| Theme | Page | Text | Artwork |
|---|:-:|:-:|---|
| **Dark** *(default)* | near black | near white | Pink and red lilies, magnolia |
| **Light** | light | dark | Cherry blossoms and pampas grass |
| **Buttermilk** | `#FFF5CC` | `#0F3C65` | A peacock on its branches, irises, blue bouquets |
| **Tangy Orange** | `#FFF7EF` | `#5A2E1B` | An orange tiger, roses, orange lilies |
| **Beige Cream** | `#FFF3D5` | `#4D694E` | Green foliage |

The **Liquid glass** page of the same menu has an **Auto light/dark** switch that follows your device's light or dark setting.

---

## Quick start

1. Open the **[live demo](https://parmar.shinyapps.io/retro-lens/)**.
2. Scroll to **The Studio**, or press **Start editing** in the hero, and upload a photo.
3. Choose a look from the archive (or press `/` and type its name).
4. Set the density with the slider or the number box.
5. Compare with **Filtered / Split / Original**. Crop, rotate, flip or stack another look if you like.
6. Click **Download** and pick **.png**, **.jpg** or **.webp**.

> Choosing a look resets density to 0%. Uploading a new photo resets the look, density, layers, rotation, flip and crop.

> The live demo runs on a free shinyapps.io plan. If it has been idle it can take a few seconds to wake up, and it pauses when the monthly active hours run out. It also uses [smaller size caps](#size-limits) than a local copy. Running it on your own computer always works.

---

## Run it locally

### Requirements

- **R 4.1 or newer** (the code uses the native pipe `|>`).
- These R packages. The app checks for them on start and tells you which are missing:

  | Package | Used for |
  |---|---|
  | `shiny` | the web app |
  | `magick` | every filter, crop, rotate and export (ImageMagick) |
  | `base64enc` | turning pictures into text for previews and share links |
  | `cachem` | an in-memory cache for rendered previews |
  | `later` | spreading the archive-thumbnail renders out over time |
  | `jsonlite` | reading and writing share-link and saved-look codes |

- **ImageMagick** comes bundled with the `magick` package on Windows and macOS. On Linux, install the system library first (see below the list).
- **No internet is needed for the page itself.** Fonts, artwork and scripts are embedded. The one exception is **Remove background**, which fetches the `onnxruntime-web` engine from the jsDelivr CDN the first time you use it.

On Linux, install ImageMagick's development library before installing `magick`:

```bash
# Debian / Ubuntu
sudo apt-get install libmagick++-dev

# Fedora
sudo dnf install ImageMagick-c++-devel
```

### Optional packages

| Package | What it adds |
|---|---|
| `future` + `promises` | Large downloads render in the background instead of freezing the page (local runs only). |
| `plumber` | The [REST API](#rest-api-optional). |
| `renv` | `lock_dependencies()` writes an `renv.lock`, so another machine can run `renv::restore()` to get the same package versions. |

### Install and run

```r
install.packages(c("shiny", "magick", "base64enc", "cachem", "later", "jsonlite"))
```

Then, from the folder that contains `app.R`:

```r
shiny::runApp("app.R")
```

or from a terminal:

```bash
Rscript -e 'shiny::runApp("app.R", launch.browser = TRUE)'
```

In RStudio you can also open the file and press **Run App**.

> `app.R` is large (about 13 MB) because the images, fonts and model are embedded. If RStudio's editor feels slow with it, do not open the file in the editor. Run it from the Console with `shiny::runApp("app.R")` and edit the code in a plain text editor instead.

### Get the code

```bash
git clone https://github.com/BERSERKER1706/Retro.git
cd Retro
```

---

## The 21 looks

| # | Look | Mood | # | Look | Mood |
|:-:|---|---|:-:|---|---|
| 1 | **Original** | The untouched photo | 12 | **Bright** | Airy and lifted |
| 2 | **Sepia** | Old family album | 13 | **Moody** | Dark and desaturated |
| 3 | **Vignette** | Dark, focused edges | 14 | **Negative** | Colours inverted |
| 4 | **Grain** | Gritty film stock | 15 | **Poster** | Flat, reduced colours |
| 5 | **Faded** | Sun-bleached memory | 16 | **Blur** | Soft focus |
| 6 | **Noir** | High-contrast black and white | 17 | **Cyanotype** | Blueprint-blue print |
| 7 | **Duotone** | Two-colour poster look | 18 | **Sunset** | Orange-pink wash |
| 8 | **Vintage** | Warm, aged print | 19 | **Emboss** | Raised, carved relief |
| 9 | **Warm** | Golden-hour glow | 20 | **Sketch** | Pencil-drawn edges |
| 10 | **Cool** | Cold, blue-leaning tones | 21 | **Pixelate** | Chunky retro pixels |
| 11 | **Dramatic** | Punchy contrast | | | |


The number in each archive tile matches this table, and `Original` is tile 01.


### How density behaves

| Slider | Effect |
|:-:|---|
| **-100%** | The opposite of the look at full strength |
| **-50%** | Exactly the unfiltered photo |
| **0%** | The look's normal strength |
| **+100%** | Double strength |

**Grain**, **Poster** and **Pixelate** have no opposite, so for them everything at or below -50% shows the unfiltered photo.

---

## Keyboard shortcuts and search

Shortcuts work once a photo is loaded, and not while you are typing in a field. The **Keyboard shortcuts on** switch in the *Shortcut keys* menu page turns them off and on (remembered in your browser).

| Key | Action |
|:-:|---|
| `←` / `→` | Previous / next look |
| `↑` / `↓` | Density ±5 (hold `Shift` for ±1) |
| `C` (hold) | Show the original |
| `M` | Change view mode |
| `R` | Reset everything |
| `F` | Fullscreen preview (`F` or `Esc` leaves it) |
| `Ctrl/Cmd + Z` | Undo |
| `Ctrl/Cmd + Y` or `Ctrl/Cmd + Shift + Z` | Redo |
| `/` or `Ctrl/Cmd + K` | Open the search palette |

**The search palette** lists everything in one place, grouped as *Go to* (sections), *Actions* (upload, download, undo, redo, crop, rotate, flip, reset, expand, add as layer, remove background, copy share link, save look, the three view modes), *Filters*, *Themes* and *Options* (the glass switches, the menu pages and the Guide). Type to narrow it, use `↑` `↓` to move and `Enter` to choose. Actions that need a photo are dimmed until you upload one.

---

## Liquid glass

Switch it on from **Menu → Liquid glass**. It is off by default.

| Option | What it does |
|---|---|
| **Liquid glass** | See-through, blurred surfaces. |
| **Glass toasts and dialogs** | The same material for notifications and pop-ups. |
| **Pointer shine** | A soft highlight follows the mouse over buttons and panels. |
| **Glass intensity** | A slider from *Normal* to *Clear*. |
| **Reduce effects** | A lighter mode for slow phones: no blur, less motion. |
| **Auto light/dark** | Follows your device's light or dark setting. |

On desktop Chromium browsers (Chrome, Edge) the rim of floating glass such as the menu, the search palette and the dock also bends the picture behind it. Other browsers get the blur without the bending.

*Upgrade in progress: more glass options are coming in a future update.*

---

## Size limits

The same file runs locally and on the free shinyapps.io plan, and it picks smaller limits when it detects it is hosted (`R_CONFIG_ACTIVE=shinyapps`, which shinyapps.io sets, or any value in `RETROLENS_HOSTED`), so several visitors fit in the free memory.

| | Local | Hosted |
|---|:-:|:-:|
| Longest side kept (download size) | 6000 px | 3000 px |
| Upload size limit | 30 MB | 20 MB |
| PNG / WebP larger than 60 megapixels | accepted | rejected (a JPG of any size is fine) |
| ImageMagick memory | default | 64 MiB memory, 32 MiB map, 1 thread |
| Preview cache | 128 MB | 32 MB |
| Background renders (`future`) | used if installed | off |

Larger photos are scaled down to the longest-side cap when they are loaded. Transparent areas of a PNG are flattened onto white. Photos are oriented by their EXIF data.

---

## How it works

```mermaid
flowchart LR
    A[Upload / paste / drop] --> B["load_photo<br/>orient, cap size, 1400 px work copy"]
    B --> C["rotate + flip + crop"]
    C --> D["apply_layers<br/>stacked layers, then the main look + density"]
    D --> E[Preview<br/>from the work copy]
    D --> F[Download<br/>re-rendered from the full-size photo]
    G[Embedded sample photos] --> H[21 archive tiles]
    H -. same dispatcher .-> D
```

- **`apply_*()` functions:** one per look, built on `magick`. The tone-based looks (Sepia, Noir, Duotone, Vintage, Warm, Cool, Dramatic, Bright, Moody, Cyanotype, Sunset) share one engine driven by the `tone_specs` table.
- **`apply_filter_by_name()`:** a single dispatcher used by the preview, the archive tiles, the download and the API, so they always match.
- **Density scaling:** `density_to_t()` maps the slider (-100 to 100) to an internal strength, from -1 (full opposite) through 0 (original) and 1 (normal) up to 2 (double). `mix_images()` blends the effect with the original.
- **Layers:** `apply_layers()` runs each stacked layer in order, then the main look.
- **Server state:** reactive values hold the layers, look, density, rotation, flip and crop. A debounced `edit_state` feeds the undo history (60 steps).
- **Preview vs download:** the preview is rendered from a 1400 px working copy and cached with `cachem`. The download goes through `render_export()`, which applies the same steps to the full-size photo.
- **Instant comparison:** the original and filtered images are layered in the browser, so switching modes and dragging the Split divider need no server round trip.
- **Share and saved looks:** a look is encoded as URL-safe base64 JSON and put after `#look=` in the link. `decode_look()` checks it strictly (known look names only, density clamped to -100..100, at most 6 layers, at most 3000 characters) before using it. Saved looks live in the browser's `localStorage`.
- **Remove background:** the U2-Net-P model (embedded in `app.R`) runs in your browser through `onnxruntime-web`. The browser then sends the resulting mask to the app so the download can be cut out too.
- **Start-up:** the embedded artwork, fonts, video and model are written once to a temporary folder (`retro-lens-art` inside `tempdir()`) and served under `/art`. The archive tiles render from the embedded sample photos, spread out with `later`.
- **Hosting:** the page sends a tiny keep-alive message every 25 seconds while it is open, so a hosted session is not dropped.

---

## Project structure

```
Retro/
├── app.R          # the whole app: filters, UI (HTML/CSS/JS), server, embedded media
├── README.md
└── assets/        # screenshots used by this README (not needed to run the app)
    ├── hero.jpg
    ├── themes.jpg
    ├── studio.jpg
    ├── split.jpg
    ├── archive.jpg
    ├── process.jpg
    └── glass-menu.jpg
```

`app.R` is about 13 MB and 68,000 lines long, but only around 6,500 of those lines are code. The rest is base64 data: artwork, fonts, the start-up video, sample photos and the background-removal model. The filter logic and the server are plain readable R. That trade-off keeps deployment to a single file.

---

## Customising

**Add a look**

1. Write an `apply_yourlook(img, t)` function (or, for a colour-tone look, add a row to `tone_specs`).
2. Add its name to `filter_names`.
3. Add a case in `apply_filter_by_name()` (tone looks are picked up automatically from `tone_specs`).
4. Add it to `WORKER_OBJECTS` if it is a new function, so background renders can see it.
5. Add a matching `sample-NN.jpg` entry to the embedded art list so its archive tile has a photo, and update the "twenty-one" copy in the page text.

**Add or change a theme:** add a row to `PALETTE_THEMES` (id, name, page colour, text colour) and a matching `html[data-theme="..."]` line in the CSS that sets `--c-bg`, `--c-ink` and `--c-accent`. The existing themes also bring their own artwork. Search for `art_orange(` in `app.R` to see how it is wired up.

**Change the look and feel:** colours, fonts and spacing are set in the CSS inside `APP_CSS`.

---

## REST API (optional)

The same filters are available as a small HTTP API. You need the `plumber` package.

```r
source("app.R")          # loads the functions without starting the web app
retro_lens_api(port = 8000)
```

| Method | Path | What it does |
|---|---|---|
| `GET` | `/health` | `{"status":"ok"}` |
| `GET` | `/filters` | The list of looks and the density range |
| `POST` | `/filter` | Send the photo as the raw request body. Query options: `name` (a look), `density` (-100 to 100), `format` (`jpeg`, `png` or `webp`), or `look` (a share-link code, instead of `name` and `density`). Returns the filtered image. |

```bash
curl -X POST "http://127.0.0.1:8000/filter?name=Sepia&density=20&format=png" \
     -H "Content-Type: application/octet-stream" \
     --data-binary @photo.jpg -o out.png
```

Errors come back as JSON with an HTTP 400 (bad input) or 413 (photo larger than the limit, 20 MB by default).

---

## Publish and update on shinyapps.io

The app runs on [shinyapps.io](https://www.shinyapps.io) from a single file.

**First time**

1. Create a folder that contains **only `app.R`** (for example `retro-lens`).
2. In your shinyapps.io dashboard, open **Account → Tokens**, press **Show**, and copy the `setAccountInfo(...)` command.
3. In R, install the publisher and paste that command:

   ```r
   install.packages("rsconnect")
   rsconnect::setAccountInfo(name = "<account>", token = "<token>", secret = "<secret>")
   ```

4. Deploy:

   ```r
   rsconnect::deployApp(appDir = "path/to/retro-lens", appFiles = "app.R",
                        appName = "retro-lens", account = "<account>")
   ```

**Updating the live app**

Replace `app.R` in that folder with the new version and run the same `deployApp(...)` call again. It replaces the running app at the same address. If R asks whether to update the existing application, answer yes (or add `forceUpdate = TRUE`).

> The white "Please Wait" page you may see for a moment on shinyapps.io belongs to the hosting service and cannot be changed from `app.R`. Retro Lens's own black start-up screen appears after it.

---

## Privacy and third-party parts

- Your photo is processed by the Shiny app that serves the page (on your computer if you run it locally, on shinyapps.io for the live demo). It is not sent anywhere else.
- **Remove background** loads the `onnxruntime-web` engine from the jsDelivr CDN the first time it is used. Everything else works without a connection.
- Saved looks, the theme, the glass options and the shortcut switch are stored only in your own browser (`localStorage`).

Third-party parts included in or fetched by `app.R`:

| Part | Licence |
|---|---|
| [Inter](https://rsms.me/inter/) and [Playfair Display](https://fonts.google.com/specimen/Playfair+Display) fonts | SIL Open Font License 1.1 |
| [Lenis](https://github.com/darkroomengineering/lenis) smooth scrolling (darkroom.engineering) | MIT |
| [U2-Net-P](https://github.com/xuebinqin/U-2-Net) cut-out model (Xuebin Qin et al.), ONNX build from the [rembg](https://github.com/danielgatis/rembg) project | Apache-2.0 (model), MIT (rembg) |
| [onnxruntime-web](https://github.com/microsoft/onnxruntime) | MIT |

---

## Troubleshooting

| Problem | Fix |
|---|---|
| `Please install the missing package(s) first` | Run the `install.packages(...)` line it prints. On Linux, install the ImageMagick development libraries first. |
| `there is no package called 'magick'` | Same fix. See [Requirements](#requirements). |
| "Only PNG, JPG or WebP photos work" | Convert HEIC or other formats to JPG first. The type is read from the file's content, so renaming a file does not help. |
| "That photo is … megapixels, which is too big for this free server" | On the live demo a PNG or WebP above 60 megapixels is refused. Use a JPG (any size), or resize it. A local run has no such limit. |
| **Remove background** does nothing or shows an error | It needs a connection the first time, to fetch `onnxruntime-web` from jsDelivr. Check the connection, a content blocker or a firewall, and try again. |
| Slow or sluggish on a big photo | Install `future` and `promises` (local runs) for background downloads, or resize the photo. Switch on **Reduce effects** in the glass menu on slow phones. |
| RStudio is slow to open `app.R` | The file is about 13 MB. Run it from the Console with `shiny::runApp("app.R")` instead of opening it in the editor. |
| The live demo says "disconnected" | The free plan sleeps when idle or runs out of monthly hours. Reload, or run it locally. |
| The page still looks old after an update | Hard-refresh the page (`Ctrl/Cmd + Shift + R`). |

---

## Roadmap

- [x] Remove background
- [x] Stackable layers, crop and undo / redo
- [x] Share links and saved looks
- [x] 5 themes and the liquid-glass interface
- [x] WebP uploads
- [x] Run filters on a downscaled copy for the live preview, and on the full image only for download
- [x] Optional REST API and `renv` lock helper
- [ ] More liquid-glass options (the menu says "Upgrade in progress")
- [ ] Split `app.R` into `R/filters.R`, `R/ui.R`, `www/` assets and `server.R`
- [ ] HEIC uploads
- [ ] A demo GIF in this README

---

## Contributing

Ideas, bug reports and new looks are welcome.

1. Fork the repo and create a branch: `git checkout -b feature/new-look`
2. Make your change and test it with `shiny::runApp("app.R")`
3. Open a pull request describing what you added

---

## Author

Built by **Sir Skull** ([@BERSERKER1706](https://github.com/BERSERKER1706)), B.Tech Computer Science student at B.K. Birla Institute of Engineering and Technology, Pilani.

If Retro Lens made your photo look better, share it with your circle, and a ⭐ on the repo is much appreciated.

---

## License

Released under the **MIT License**. See the [LICENSE](LICENSE) file for details. Third-party parts keep their own licences, listed [above](#privacy-and-third-party-parts).

<div align="center">

<br>

**[▶ Open Retro Lens](https://parmar.shinyapps.io/retro-lens/)**

<sub>Shot on R · Developed in Shiny · Printed with magick</sub>

</div>
