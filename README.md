# fplot-qt-test

An example Fortran GUI program that shows plots made with
[fplotlib](https://github.com/fortran-lang/fplotlib) in a window built with
[qt-fortran](https://github.com/jacobwilliams/qt-fortran).

![Screenshot](media/screenshot.png)

## Build and run

```sh
pixi run run                                         # open the GUI
pixi run run -- -- --screenshot media/screenshot.png # save a screenshot and exit
```
