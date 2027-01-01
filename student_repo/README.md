# ESM 232 / EDS 230: Environmental Modelling

Course materials, added as we go through the quarter. Slides, schedule and assignments are on the [course website](https://naomitague.github.io/ESM232_course/).

## Getting the materials

**With git (recommended):** fork this repository, clone your fork, and add this repository as an upstream remote:

```
git remote add upstream https://github.com/naomitague/EDS-230-ESM-232-W27.git
```

Then before each class:

```
git pull upstream main
```

**Without git:** use the *Download course materials* button on the course website. You get everything shared so far as a zip file, so download it again when new materials are added.

## Full lectures and scaffolds

Many lectures come in two versions:

- **The full lecture** (for example `lecture7_sensitivity.qmd`) has all of the code, including answers to the in-class exercises. Use it to take notes.
- **The scaffold** (for example `lecture7_sensitivity_scaffold.qmd`) has gaps to fill in during class. When we use one, try it yourself before looking at the full version: working it out is how you learn it.

## Before you add notes or fill in a scaffold: save a copy

Save a copy with a new name (for example `my_lecture7.qmd`) **in the same folder**, and work in the copy. Then pulling new materials will never conflict with, or overwrite, your work.

## What's here

| Folder | Contents |
|---|---|
| `lectures_qmd/` | Full lectures, and scaffolds to fill in during class |
| `DiscussionSections/` | Discussion section materials |
| `assignments/` | Assignment instructions |
| `R/` | Functions used in the lectures |
| `Data/` | Data used in the lectures |
| `papers/` | Papers linked from the lectures |

Some folders appear later in the quarter.

Keep the folders together: the code finds functions and data with paths such as `here("R/solarpv.R")`. Open the whole folder in Positron, or open the `.Rproj` file in RStudio.
