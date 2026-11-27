!> Example GUI program: a Qt window (qt-fortran) showing a plot made by fplotlib.
!>
!> The controls on the left choose a function and its parameters. Whenever one
!> changes, fplotlib draws the figure into an SVG string in memory (render_svg),
!> and a QSvgRenderer paints that SVG into a custom widget on the right. No
!> temporary files are needed. "Save plot..." writes the current figure to
!> SVG, PNG, PDF or EPS with fplotlib's savefig.
!>
!> Run with `--screenshot out.png` to save an image of the window and exit.

module plot_gui

    use qt
    use iso_c_binding, only: c_double
    use fplotlib, only: dp, figure, plot, title, xlabel, ylabel, grid, legend, &
                        fill_between, render_svg, savefig, status_t
    implicit none

    private
    public :: gui_state, build_window, regenerate, on_screenshot

    real(dp), parameter :: pi = acos(-1.0_dp)
    real(dp), parameter :: fig_dpi = 100.0_dp  !! fplotlib dots per inch: pixels <-> figsize

    character(len=*), parameter :: function_names(4) = [character(len=16) :: &
        'Damped sine', 'Gaussian pulse', 'Sinc', 'Chirp']

    !> Everything the slots need: the widgets and the current plot.
    type :: gui_state
        type(QMainWindow) :: window
        type(QStatusBar) :: status
        type(QComboBox) :: func
        type(QDoubleSpinBox) :: frequency
        type(QDoubleSpinBox) :: damping
        type(QSpinBox) :: npoints
        type(QCheckBox) :: show_grid
        type(QCheckBox) :: show_envelope
        type(QCheckBox) :: fill
        type(QtfWidget) :: canvas
        type(QSvgRenderer) :: svg
        character(len=:), allocatable :: screenshot  !! set by --screenshot
    end type gui_state

contains

    ! ------------------------------------------------------------------
    ! plotting (fplotlib)

    !> Draw the current figure with fplotlib, sized to fit the canvas.
    subroutine make_figure(s)
        type(gui_state), intent(inout) :: s
        real(dp), allocatable :: x(:), y(:), env(:)
        real(dp) :: f, d, w, h
        integer :: i, n, which

        which = s%func%currentIndex() + 1
        f = s%frequency%value()
        d = s%damping%value()
        n = s%npoints%value()

        allocate(x(n), y(n), env(n))
        do i = 1, n
            select case (which)
            case (1, 4)
                x(i) = 10.0_dp * real(i - 1, dp) / real(n - 1, dp)
            case default
                x(i) = -10.0_dp + 20.0_dp * real(i - 1, dp) / real(n - 1, dp)
            end select
        end do

        select case (which)
        case (1)  ! damped sine
            env = exp(-d * x)
            y = env * sin(2.0_dp * pi * f * x)
        case (2)  ! Gaussian pulse
            env = exp(-(d * x)**2)
            y = env * cos(2.0_dp * pi * f * x)
        case (3)  ! sinc
            env = 1.0_dp / max(abs(pi * f * x), 1.0_dp)
            where (abs(x) < 1.0e-12_dp)
                y = 1.0_dp
            elsewhere
                y = sin(pi * f * x) / (pi * f * x)
            end where
        case default  ! chirp: frequency grows linearly with x
            env = exp(-d * x)
            y = env * sin(2.0_dp * pi * f * x * (1.0_dp + 0.2_dp * x))
        end select

        ! One figure (number 1), redrawn from scratch at the canvas's size
        w = max(s%canvas%width(), 200) / fig_dpi
        h = max(s%canvas%height(), 150) / fig_dpi
        call figure(num=1, figsize=[w, h], dpi=fig_dpi)

        if (s%fill%isChecked()) call fill_between(x, y, alpha=0.25_dp, color='C0')
        call plot(x, y, 'C0-', label=trim(function_names(which)), lw=2.0_dp)
        if (s%show_envelope%isChecked()) then
            call plot(x, env, 'C1--', label='envelope')
            call plot(x, -env, 'C1--', label='_nolegend')
        end if
        call title(trim(function_names(which)) // ' (fplotlib + qt-fortran)')
        call xlabel('$x$')
        call ylabel('$y(x)$')
        call grid(s%show_grid%isChecked())
        call legend()
    end subroutine make_figure

    !> Redraw the figure, hand its SVG to the renderer and repaint the canvas.
    subroutine regenerate(s)
        type(gui_state), intent(inout) :: s
        character(len=:), allocatable :: svg
        type(status_t) :: stat
        call make_figure(s)
        svg = render_svg(status=stat)
        if (.not. stat%ok()) then
            call s%status%showMessage('fplotlib could not render the plot: ' // trim(stat%message))
            return
        end if
        if (.not. s%svg%load(svg)) call s%status%showMessage('Qt could not read the SVG from fplotlib')
        call s%canvas%update()
    end subroutine regenerate

    ! ------------------------------------------------------------------
    ! slots (one per signal argument kind; all just regenerate the plot)

    subroutine on_change(data)
        class(*), intent(inout), optional :: data
        select type (s => data)
        type is (gui_state)
            call regenerate(s)
        end select
    end subroutine on_change

    subroutine on_change_int(value, data)
        integer, intent(in) :: value
        class(*), intent(inout), optional :: data
        call on_change(data)
    end subroutine on_change_int

    subroutine on_change_double(value, data)
        real(c_double), intent(in) :: value
        class(*), intent(inout), optional :: data
        call on_change(data)
    end subroutine on_change_double

    subroutine on_change_bool(value, data)
        logical, intent(in) :: value
        class(*), intent(inout), optional :: data
        call on_change(data)
    end subroutine on_change_bool

    !> The canvas changed size: redraw the figure to the new aspect ratio.
    subroutine on_resize(event, data)
        type(QResizeEvent), intent(in) :: event
        class(*), intent(inout), optional :: data
        call on_change(data)
    end subroutine on_resize

    !> Paint the SVG that fplotlib produced, filling the canvas.
    subroutine on_paint(painter, data)
        type(QPainter), intent(inout) :: painter
        class(*), intent(inout), optional :: data
        select type (s => data)
        type is (gui_state)
            call painter%fillRect(0, 0, painter%deviceWidth(), painter%deviceHeight(), QColor(255, 255, 255))
            if (s%svg%isValid()) &
                call s%svg%render(painter, 0.0_c_double, 0.0_c_double, &
                                  real(painter%deviceWidth(), c_double), real(painter%deviceHeight(), c_double))
        end select
    end subroutine on_paint

    !> Save the current figure with fplotlib (the extension picks the format).
    subroutine on_save(data)
        class(*), intent(inout), optional :: data
        character(len=:), allocatable :: path
        type(status_t) :: stat
        integer :: button
        select type (s => data)
        type is (gui_state)
            path = QFileDialog_getSaveFileName('Save plot', 'plot.png', &
                       'Images (*.png *.svg *.pdf *.eps)', parent=s%window)
            if (path == '') return
            select case (lower_ext(path))
            case ('png', 'svg', 'pdf', 'eps')
            case default
                path = path // '.png'
            end select
            call make_figure(s)
            call savefig(path, dpi=150.0_dp, status=stat)
            if (stat%ok()) then
                call s%status%showMessage('Saved ' // path, 4000)
            else
                button = QMessageBox_warning('Save plot', 'Could not write ' // path // ': ' // &
                                             trim(stat%message), parent=s%window)
            end if
        end select
    end subroutine on_save

    subroutine on_quit(data)
        class(*), intent(inout), optional :: data
        call QApplication_quit()
    end subroutine on_quit

    !> For --screenshot: grab the window into a PNG and quit.
    subroutine on_screenshot(data)
        class(*), intent(inout), optional :: data
        type(QPixmap) :: pix
        select type (s => data)
        type is (gui_state)
            pix = s%window%grab()
            if (pix%save(s%screenshot)) then
                write(*, '(A)') 'Wrote ' // s%screenshot
            else
                write(*, '(A)') 'Could not write ' // s%screenshot
            end if
            call pix%delete()
        end select
        call QApplication_quit()
    end subroutine on_screenshot

    !> File extension of `path`, in lower case ('' if none).
    pure function lower_ext(path) result(ext)
        character(len=*), intent(in) :: path
        character(len=:), allocatable :: ext
        integer :: i, k
        k = index(path, '.', back=.true.)
        if (k == 0 .or. k < index(path, '/', back=.true.)) then
            ext = ''
            return
        end if
        ext = path(k+1:)
        do i = 1, len(ext)
            if (ext(i:i) >= 'A' .and. ext(i:i) <= 'Z') ext(i:i) = achar(iachar(ext(i:i)) + 32)
        end do
    end function lower_ext

    ! ------------------------------------------------------------------
    ! window

    !> Build the main window: a control panel beside the plot canvas.
    subroutine build_window(s)
        type(gui_state), intent(inout), target :: s
        type(QWidget) :: central, panel
        type(QHBoxLayout) :: hbox
        type(QVBoxLayout) :: vbox
        type(QFormLayout) :: form
        type(QGroupBox) :: params
        type(QPushButton) :: save, quit

        s%window = QMainWindow()
        call s%window%setWindowTitle('fplotlib + qt-fortran')
        s%status = s%window%statusBar()

        ! controls
        s%func = QComboBox()
        call s%func%addItems(function_names)
        s%frequency = QDoubleSpinBox()
        call s%frequency%setRange(0.05_dp, 5.0_dp)
        call s%frequency%setSingleStep(0.05_dp)
        call s%frequency%setValue(0.5_dp)
        s%damping = QDoubleSpinBox()
        call s%damping%setRange(0.0_dp, 2.0_dp)
        call s%damping%setSingleStep(0.05_dp)
        call s%damping%setValue(0.25_dp)
        s%npoints = QSpinBox()
        call s%npoints%setRange(10, 5000)
        call s%npoints%setSingleStep(50)
        call s%npoints%setValue(500)
        s%show_grid = QCheckBox('Show grid')
        call s%show_grid%setChecked(.true.)
        s%show_envelope = QCheckBox('Show envelope')
        call s%show_envelope%setChecked(.true.)
        s%fill = QCheckBox('Fill under curve')
        save = QPushButton('Save plot...')
        quit = QPushButton('Quit')

        params = QGroupBox('Function')
        form = QFormLayout(params)
        call form%addRow('Shape', s%func)
        call form%addRow('Frequency', s%frequency)
        call form%addRow('Damping', s%damping)
        call form%addRow('Points', s%npoints)

        panel = QWidget()
        vbox = QVBoxLayout(panel)
        call vbox%addWidget(params)
        call vbox%addWidget(s%show_grid)
        call vbox%addWidget(s%show_envelope)
        call vbox%addWidget(s%fill)
        call vbox%addStretch()
        call vbox%addWidget(save)
        call vbox%addWidget(quit)

        ! plot canvas
        s%canvas = QtfWidget()
        call s%canvas%setMinimumSize(480, 360)
        s%svg = QSvgRenderer(parent=s%window)

        central = QWidget()
        hbox = QHBoxLayout(central)
        call hbox%addWidget(panel)
        call hbox%addWidget(s%canvas, stretch=1)
        call s%window%setCentralWidget(central)

        ! signals -> slots
        call s%func%currentIndexChanged%connect(on_change_int, s)
        call s%frequency%valueChanged%connect(on_change_double, s)
        call s%damping%valueChanged%connect(on_change_double, s)
        call s%npoints%valueChanged%connect(on_change_int, s)
        call s%show_grid%toggled%connect(on_change_bool, s)
        call s%show_envelope%toggled%connect(on_change_bool, s)
        call s%fill%toggled%connect(on_change_bool, s)
        call s%canvas%paintEvent%connect(on_paint, s)
        call s%canvas%resizeEvent%connect(on_resize, s)
        call save%clicked%connect(on_save, s)
        call quit%clicked%connect(on_quit, s)

        call s%status%showMessage('Change a control to redraw the plot')
    end subroutine build_window

end module plot_gui

!> Main program: create the application, show the window, run the event loop.
program main

    use qt
    use plot_gui
    implicit none

    type(QApplication) :: app
    type(gui_state), target :: s
    character(len=1024) :: arg
    integer :: ierr

    app = QApplication()
    call build_window(s)

    call get_command_argument(1, arg)
    if (arg == '--screenshot') then
        call get_command_argument(2, arg)
        s%screenshot = trim(arg)
        if (s%screenshot == '') s%screenshot = 'screenshot.png'
    end if

    call s%window%resize(1000, 600)
    call s%window%show()
    call regenerate(s)

    if (allocated(s%screenshot)) call QTimer_singleShot(500, on_screenshot, s)
    ierr = app%exec()

end program main
