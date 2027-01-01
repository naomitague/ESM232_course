# ESM 232 / EDS 230 course site: instructor notes

This repository builds the [course website](https://naomitague.github.io/ESM232_course/). Students get their files from a separate repository, [EDS-230-ESM-232-W27](https://github.com/naomitague/EDS-230-ESM-232-W27), which is filled by a script. Edit files here, never in the student repository.

## Before each class

Run the commands in the terminal, from this folder.

1.  **Release the lecture.** In `_quarto.yml`, remove the `# ` in front of the lecture in **two places**: the `render:` list near the top, and the `Lectures` menu (two lines, `- text:` and `href:`). Do the same for any assignment or discussion that goes with it.

    The first time you release a discussion, also uncomment the two lines that start the Discussion menu (`- text: "Discussion"` and `menu:`).

2.  **Build the website.**

    ```
    quarto render
    ```

3.  **Publish the website.** It updates a minute or so after the push.

    ```
    git add -A
    git commit -m "Release lecture 2"
    git push
    ```

4.  **Share the files with students.** Check the list it shows, then type `y`.

    ```
    Rscript share_with_students.R
    ```

    This shares the full lecture and its scaffold, plus the R functions, data, images and papers they use. Your speaker notes and comments are left out. If it lists links to pages that aren't released yet, such as an assignment, release those too or the link won't work for students.

## Other things you might need

| To do this | Run |
|---|---|
| Preview the whole course, including hidden lectures | `quarto preview --profile all` |
| See what would be shared, without sharing it | `Rscript share_with_students.R --check` |
| Share only the scaffold of a lecture that isn't released | `Rscript share_with_students.R lecture7_sensitivity` |
| Update the syllabus PDF after editing `syllabus.qmd` | `quarto render syllabus.qmd`, then steps 2 and 3 |

-   **Lectures 11 and 13 are reviewed before class.** Release lecture 11 at the same time as lecture 10, and lecture 13 at the same time as lecture 12, so that students have the full file early.
-   **Fixed a mistake in something already released?** Repeat steps 2 to 4.
-   **Changed the schedule?** Update it in both `index.qmd` and `syllabus.qmd`.
-   **Added a new lecture?** Add it to `_quarto.yml` and `_quarto-all.yml`, in the render list and the menu of each.
-   **Student README:** edit `student_repo/README.md` here; the script copies it over.
