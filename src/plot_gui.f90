!> Example GUI program: a Qt window (qt-fortran) showing a plot made by fplotlib.
!>
!> The controls on the left choose a function and its parameters. Whenever one
!> changes, fplotlib draws the figure into an SVG string in memory (render_svg),
!> and a QSvgRenderer paints that SVG into a custom widget on the right. No
!> temporary files are needed. "Save plot..." writes the current figure to
!> SVG, PNG, PDF or EPS with fplotlib's savefig.
!>
!> The toolbar above the plot picks what the mouse does on it:
!>   - Zoom: drag a rectangle; the plot is redrawn with those x/y limits.
!>   - Pan:  click and drag to move the view.
!>   - Reset view (or double-click the plot): back to the automatic limits.
!> The axes box is pinned to fixed pixel margins (subplots_adjust), so a mouse
!> position maps directly to data coordinates through the axis limits.
!> When zoomed or panned, the data are clipped to the view here, in Fortran:
!> fplotlib's SVG clips with <clipPath>, but Qt's SVG renderer ignores it, so
!> lines would otherwise run out over the margins.
!>
!> Run with `--screenshot out.png` to save an image of the window and exit.

module plot_gui

    use qt
    use iso_c_binding, only: c_double
    use ieee_arithmetic, only: ieee_value, ieee_quiet_nan
    use fplotlib, only: dp, figure, plot, title, xlabel, ylabel, grid, legend, &
                        fill_between, render_svg, savefig, status_t, &
                        subplots_adjust, xlim, ylim, get_xlim, get_ylim
    implicit none

    private
    public :: gui_state, build_window, regenerate, on_screenshot

    real(dp), parameter :: pi = acos(-1.0_dp)
    real(dp), parameter :: fig_dpi = 100.0_dp  !! fplotlib dots per inch: pixels <-> figsize

    ! Margins around the axes box, in pixels (room for tick labels, axis labels and title)
    real(dp), parameter :: margin_left = 80.0_dp, margin_right = 20.0_dp
    real(dp), parameter :: margin_top = 40.0_dp, margin_bottom = 55.0_dp

    integer, parameter :: mode_zoom = 0, mode_pan = 1  !! what dragging on the plot does

    ! Toolbar icons: the shapes of 24 x 24 SVGs, stroked in the palette's
    ! button text color (so they suit light and dark themes); see svg_icon.
    character(len=*), parameter :: zoom_shape = &
        '<circle cx="10" cy="10" r="6.5"/><path d="M14.8 14.8L21 21M7 10h6M10 7v6"/>'
    character(len=*), parameter :: pan_shape = &
        '<path d="M8 13V5.5a1.5 1.5 0 0 1 3 0V11M11 10.5V4a1.5 1.5 0 0 1 3 0v6.5' // &
        'M14 10.5V5.5a1.5 1.5 0 0 1 3 0V11M17 11V8.5a1.5 1.5 0 0 1 3 0V14c0 4-3 7-7 7h-1' // &
        'c-2.8 0-4.3-1.3-5.8-3.8L3.4 13.5a1.5 1.5 0 0 1 2.5-1.6L8 14.5"/>'
    character(len=*), parameter :: home_shape = &
        '<path d="M3 11.5L12 4l9 7.5M5.5 9.5V20h4.5v-5.5h4V20h4.5V9.5"/>'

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
        type(QActionGroup) :: modes      !! Zoom / Pan toolbar buttons
        type(QAction) :: zoom_action, pan_action, reset_action

        ! view state
        integer :: mode = mode_zoom
        logical :: user_view = .false.   !! limits set by zoom/pan (else autoscaled)
        real(dp) :: xlo = 0, xhi = 1, ylo = 0, yhi = 1  !! limits of the plot on screen
        real(dp) :: left = 0, right = 1, top = 0, bottom = 1  !! axes box, canvas pixels

        ! mouse drag state
        logical :: dragging = .false.
        real(dp) :: x0 = 0, y0 = 0, x1 = 0, y1 = 0     !! drag start and current point, pixels
        real(dp) :: xlo0 = 0, xhi0 = 1, ylo0 = 0, yhi0 = 1  !! limits when a pan started

        character(len=:), allocatable :: screenshot  !! set by --screenshot
    end type gui_state

contains

    ! ------------------------------------------------------------------
    ! plotting (fplotlib)

    !> Draw the current figure with fplotlib, sized to fit the canvas.
    subroutine make_figure(s)
        type(gui_state), intent(inout) :: s
        real(dp), allocatable :: x(:), y(:), env(:), xc(:), yc(:)
        real(dp) :: f, d, w, h, wpx, hpx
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
        wpx = max(s%canvas%width(), 200)
        hpx = max(s%canvas%height(), 150)
        w = wpx / fig_dpi
        h = hpx / fig_dpi
        call figure(num=1, figsize=[w, h], dpi=fig_dpi)

        ! Pin the axes box so pixels can be mapped to data (figure fractions,
        ! measured from the bottom left), and remember it in canvas pixels.
        call subplots_adjust(left=margin_left / wpx, right=1.0_dp - margin_right / wpx, &
                             bottom=margin_bottom / hpx, top=1.0_dp - margin_top / hpx)
        s%left = margin_left
        s%right = wpx - margin_right
        s%top = margin_top
        s%bottom = hpx - margin_bottom

        if (s%fill%isChecked()) then
            call clip_band(s, x, y, xc, yc)
            ! down to y = 0, or to the nearest edge of the view if 0 is outside it
            if (size(xc) > 1) call fill_between(xc, yc, spread(max(min(0.0_dp, s%yhi), s%ylo), 1, size(xc)), &
                                                alpha=0.25_dp, color='C0')
        end if
        call clip_line(s, x, y, xc, yc)
        call plot(xc, yc, 'C0-', label=trim(function_names(which)), lw=2.0_dp)
        if (s%show_envelope%isChecked()) then
            call clip_line(s, x, env, xc, yc)
            call plot(xc, yc, 'C1--', label='envelope')
            call clip_line(s, x, -env, xc, yc)
            call plot(xc, yc, 'C1--', label='_nolegend')
        end if
        call title(trim(function_names(which)) // ' (fplotlib + qt-fortran)')
        call xlabel('$x$')
        call ylabel('$y(x)$')
        call grid(s%show_grid%isChecked())
        call legend()

        ! Zoomed or panned: use those limits. Then read back what is shown.
        if (s%user_view) then
            call xlim(s%xlo, s%xhi)
            call ylim(s%ylo, s%yhi)
        end if
        call get_xlim(s%xlo, s%xhi)
        call get_ylim(s%ylo, s%yhi)
    end subroutine make_figure

    !> The polyline (x, y) cut to the zoom/pan view: points outside are dropped,
    !> segments crossing an edge end on it, and separate pieces are split by a
    !> NaN (a gap for fplotlib). Unchanged when the limits are automatic.
    subroutine clip_line(s, x, y, xc, yc)
        type(gui_state), intent(in) :: s
        real(dp), intent(in) :: x(:), y(:)
        real(dp), allocatable, intent(out) :: xc(:), yc(:)
        real(dp) :: t0, t1, nan, xa, ya, xb, yb
        integer :: i, m
        logical :: joined   !! the previous segment ended inside, where this one starts

        if (.not. s%user_view) then
            xc = x;  yc = y
            return
        end if
        nan = ieee_value(nan, ieee_quiet_nan)
        allocate(xc(3 * size(x)), yc(3 * size(x)))
        m = 0
        joined = .false.
        do i = 1, size(x) - 1
            if (.not. clip_segment(s, x(i), y(i), x(i+1), y(i+1), t0, t1)) then
                joined = .false.
                cycle
            end if
            xa = x(i) + t0 * (x(i+1) - x(i));  ya = y(i) + t0 * (y(i+1) - y(i))
            xb = x(i) + t1 * (x(i+1) - x(i));  yb = y(i) + t1 * (y(i+1) - y(i))
            if (.not. (joined .and. t0 == 0.0_dp)) then
                if (m > 0) then   ! a new piece: break the line
                    m = m + 1;  xc(m) = nan;  yc(m) = nan
                end if
                m = m + 1;  xc(m) = xa;  yc(m) = ya
            end if
            m = m + 1;  xc(m) = xb;  yc(m) = yb
            joined = t1 == 1.0_dp
        end do
        if (m == 0) then   ! nothing in view: one invisible point keeps the legend entry
            m = 1;  xc(1) = nan;  yc(1) = nan
        end if
        xc = xc(1:m);  yc = yc(1:m)
    end subroutine clip_line

    !> Liang-Barsky: the part t0..t1 (0 <= t0 <= t1 <= 1) of the segment from
    !> (xa, ya) to (xb, yb) inside the view; false if none of it is.
    logical function clip_segment(s, xa, ya, xb, yb, t0, t1) result(visible)
        type(gui_state), intent(in) :: s
        real(dp), intent(in) :: xa, ya, xb, yb
        real(dp), intent(out) :: t0, t1
        real(dp) :: p(4), q(4), r
        integer :: k
        p = [-(xb - xa), xb - xa, -(yb - ya), yb - ya]
        q = [xa - s%xlo, s%xhi - xa, ya - s%ylo, s%yhi - ya]
        t0 = 0.0_dp;  t1 = 1.0_dp
        visible = .false.
        do k = 1, 4
            if (p(k) == 0.0_dp) then
                if (q(k) < 0.0_dp) return   ! parallel to this edge and outside it
            else
                r = q(k) / p(k)
                if (p(k) < 0.0_dp) then
                    t0 = max(t0, r)
                else
                    t1 = min(t1, r)
                end if
            end if
        end do
        visible = t0 <= t1
    end function clip_segment

    !> The curve (x increasing) for fill_between, cut to the view: x limited to
    !> [xlo, xhi] (interpolated at the ends) and y clamped to [ylo, yhi], which
    !> leaves exactly the part of the filled band inside the view.
    subroutine clip_band(s, x, y, xc, yc)
        type(gui_state), intent(in) :: s
        real(dp), intent(in) :: x(:), y(:)
        real(dp), allocatable, intent(out) :: xc(:), yc(:)
        real(dp) :: a, b
        if (.not. s%user_view) then
            xc = x;  yc = y
            return
        end if
        a = max(s%xlo, x(1))
        b = min(s%xhi, x(size(x)))
        if (a >= b) then
            allocate(xc(0), yc(0))
            return
        end if
        xc = [a, pack(x, x > a .and. x < b), b]
        yc = [interp(a), pack(y, x > a .and. x < b), interp(b)]
        yc = min(max(yc, s%ylo), s%yhi)
    contains
        real(dp) function interp(xv)
            real(dp), intent(in) :: xv
            integer :: j
            j = min(max(count(x <= xv), 1), size(x) - 1)
            interp = y(j) + (xv - x(j)) / (x(j+1) - x(j)) * (y(j+1) - y(j))
        end function interp
    end subroutine clip_band

    !> Data coordinates of the canvas pixel (px, py).
    subroutine to_data(s, px, py, x, y)
        type(gui_state), intent(in) :: s
        real(dp), intent(in) :: px, py
        real(dp), intent(out) :: x, y
        x = s%xlo + (px - s%left) / (s%right - s%left) * (s%xhi - s%xlo)
        y = s%ylo + (s%bottom - py) / (s%bottom - s%top) * (s%yhi - s%ylo)
    end subroutine to_data

    !> True if the canvas pixel (px, py) is inside the axes box.
    logical function in_axes(s, px, py)
        type(gui_state), intent(in) :: s
        real(dp), intent(in) :: px, py
        in_axes = px >= s%left .and. px <= s%right .and. py >= s%top .and. py <= s%bottom
    end function in_axes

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

    !> A different function: start again from the automatic limits.
    subroutine on_shape(index, data)
        integer, intent(in) :: index
        class(*), intent(inout), optional :: data
        select type (s => data)
        type is (gui_state)
            s%user_view = .false.
            call regenerate(s)
        end select
    end subroutine on_shape

    ! ------------------------------------------------------------------
    ! zoom and pan

    !> Toolbar: Zoom (0) or Pan (1) was chosen.
    subroutine on_mode(index, data)
        integer, intent(in) :: index
        class(*), intent(inout), optional :: data
        select type (s => data)
        type is (gui_state)
            s%mode = index
            s%dragging = .false.
            if (s%mode == mode_pan) then
                call s%canvas%setCursor(Qt_OpenHandCursor)
                call s%status%showMessage('Pan: click and drag the plot', 3000)
            else
                call s%canvas%setCursor(Qt_CrossCursor)
                call s%status%showMessage('Zoom: drag a rectangle on the plot', 3000)
            end if
            call s%canvas%update()
        end select
    end subroutine on_mode

    !> Toolbar "Reset view", or a double-click on the plot.
    subroutine on_reset(data)
        class(*), intent(inout), optional :: data
        select type (s => data)
        type is (gui_state)
            s%user_view = .false.
            s%dragging = .false.
            call regenerate(s)
        end select
    end subroutine on_reset

    subroutine on_double_click(event, data)
        type(QMouseEvent), intent(in) :: event
        class(*), intent(inout), optional :: data
        call on_reset(data)
    end subroutine on_double_click

    !> Left button down inside the axes: start a zoom rectangle or a pan.
    subroutine on_press(event, data)
        type(QMouseEvent), intent(in) :: event
        class(*), intent(inout), optional :: data
        select type (s => data)
        type is (gui_state)
            if (event%button() /= Qt_LeftButton) return
            if (.not. in_axes(s, event%x(), event%y())) return
            s%dragging = .true.
            s%x0 = event%x();  s%y0 = event%y()
            s%x1 = s%x0;       s%y1 = s%y0
            s%xlo0 = s%xlo;  s%xhi0 = s%xhi
            s%ylo0 = s%ylo;  s%yhi0 = s%yhi
            if (s%mode == mode_pan) call s%canvas%setCursor(Qt_ClosedHandCursor)
        end select
    end subroutine on_press

    !> Mouse moved: show the data coordinates; update the zoom rectangle or pan.
    subroutine on_move(event, data)
        type(QMouseEvent), intent(in) :: event
        class(*), intent(inout), optional :: data
        real(dp) :: x, y, dx, dy
        character(len=64) :: msg
        select type (s => data)
        type is (gui_state)
            if (s%dragging) then
                ! keep the rectangle inside the axes box
                s%x1 = min(max(event%x(), s%left), s%right)
                s%y1 = min(max(event%y(), s%top), s%bottom)
                if (s%mode == mode_pan) then
                    ! shift the limits from where the pan started, so the
                    ! point grabbed stays under the cursor
                    dx = (event%x() - s%x0) / (s%right - s%left) * (s%xhi0 - s%xlo0)
                    dy = (event%y() - s%y0) / (s%bottom - s%top) * (s%yhi0 - s%ylo0)
                    s%xlo = s%xlo0 - dx;  s%xhi = s%xhi0 - dx
                    s%ylo = s%ylo0 + dy;  s%yhi = s%yhi0 + dy
                    s%user_view = .true.
                    call regenerate(s)
                else
                    call s%canvas%update()   ! just repaint the zoom rectangle
                end if
            end if
            if (in_axes(s, event%x(), event%y())) then
                call to_data(s, event%x(), event%y(), x, y)
                write(msg, '(A,ES12.4,A,ES12.4)') 'x =', x, '    y =', y
                call s%status%showMessage(trim(msg))
            end if
        end select
    end subroutine on_move

    !> Left button up: finish the zoom (redraw with the rectangle's limits) or pan.
    subroutine on_release(event, data)
        type(QMouseEvent), intent(in) :: event
        class(*), intent(inout), optional :: data
        real(dp) :: xa, ya, xb, yb
        select type (s => data)
        type is (gui_state)
            if (event%button() /= Qt_LeftButton .or. .not. s%dragging) return
            s%dragging = .false.
            if (s%mode == mode_pan) then
                call s%canvas%setCursor(Qt_OpenHandCursor)
                return
            end if
            ! a rectangle only a few pixels across is a click, not a zoom
            if (abs(s%x1 - s%x0) < 5.0_dp .or. abs(s%y1 - s%y0) < 5.0_dp) then
                call s%canvas%update()   ! remove the rectangle
                return
            end if
            call to_data(s, s%x0, s%y0, xa, ya)
            call to_data(s, s%x1, s%y1, xb, yb)
            s%xlo = min(xa, xb);  s%xhi = max(xa, xb)
            s%ylo = min(ya, yb);  s%yhi = max(ya, yb)
            s%user_view = .true.
            call regenerate(s)
        end select
    end subroutine on_release

    !> The canvas changed size: redraw the figure to the new aspect ratio.
    subroutine on_resize(event, data)
        type(QResizeEvent), intent(in) :: event
        class(*), intent(inout), optional :: data
        call on_change(data)
    end subroutine on_resize

    !> Show the SVG that fplotlib produced, filling the canvas, and, while a zoom
    !> drag is in progress, the zoom rectangle on top of it (drawn by Qt).
    subroutine on_paint(painter, data)
        type(QPainter), intent(inout) :: painter
        class(*), intent(inout), optional :: data
        select type (s => data)
        type is (gui_state)
            if (s%svg%isValid()) &
                call s%svg%render(painter, 0.0_c_double, 0.0_c_double, &
                                  real(painter%deviceWidth(), c_double), real(painter%deviceHeight(), c_double))
            if (s%dragging .and. s%mode == mode_zoom) then
                call painter%setPen(QPen(QColor(30, 90, 200), 1.0_c_double, Qt_DashLine))
                call painter%setBrush(QColor(30, 90, 200, 40))
                call painter%drawRect(min(s%x0, s%x1), min(s%y0, s%y1), abs(s%x1 - s%x0), abs(s%y1 - s%y0))
            end if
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
        type(QHBoxLayout) :: hbox, tool_row
        type(QVBoxLayout) :: vbox, plot_box
        type(QFormLayout) :: form
        type(QGroupBox) :: params
        type(QPushButton) :: save, quit
        type(QWidget) :: plot_area

        s%window = QMainWindow()
        call s%window%setWindowTitle('fplotlib + qt-fortran')
        s%status = s%window%statusBar()

        ! toolbar actions: what the mouse does on the plot
        s%zoom_action = QAction('Zoom', s%window)
        call s%zoom_action%setCheckable(.true.)
        call s%zoom_action%setChecked(.true.)
        call s%zoom_action%setToolTip('Drag a rectangle on the plot to zoom in')
        s%pan_action = QAction('Pan', s%window)
        call s%pan_action%setCheckable(.true.)
        call s%pan_action%setToolTip('Click and drag the plot to move it')
        s%modes = QActionGroup(s%window)   ! exclusive: one checked at a time
        call s%modes%addAction(s%zoom_action)
        call s%modes%addAction(s%pan_action)
        s%reset_action = QAction('Reset view', s%window)
        call set_icons(s)
        call s%reset_action%setToolTip('Back to the automatic limits (or double-click the plot)')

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
        call s%canvas%setMouseTracking(.true.)   ! move events without a button, for the readout
        call s%canvas%setCursor(Qt_CrossCursor)
        s%svg = QSvgRenderer(parent=s%window)

        ! plot area: a row of tool buttons above the canvas
        plot_area = QWidget()
        plot_box = QVBoxLayout(plot_area)
        call plot_box%setContentsMargins(0, 0, 0, 0)
        call plot_box%setSpacing(2)
        tool_row = QHBoxLayout()
        call tool_row%addWidget(tool_button(s%zoom_action))
        call tool_row%addWidget(tool_button(s%pan_action))
        call tool_row%addSpacing(8)
        call tool_row%addWidget(tool_button(s%reset_action))
        call tool_row%addStretch()
        call plot_box%addLayout(tool_row)
        call plot_box%addWidget(s%canvas, stretch=1)

        central = QWidget()
        hbox = QHBoxLayout(central)
        call hbox%addWidget(panel)
        call hbox%addWidget(plot_area, stretch=1)
        call s%window%setCentralWidget(central)

        ! signals -> slots
        call s%func%currentIndexChanged%connect(on_shape, s)
        call s%frequency%valueChanged%connect(on_change_double, s)
        call s%damping%valueChanged%connect(on_change_double, s)
        call s%npoints%valueChanged%connect(on_change_int, s)
        call s%show_grid%toggled%connect(on_change_bool, s)
        call s%show_envelope%toggled%connect(on_change_bool, s)
        call s%fill%toggled%connect(on_change_bool, s)
        call s%canvas%paintEvent%connect(on_paint, s)
        call s%canvas%resizeEvent%connect(on_resize, s)
        call s%canvas%mousePressEvent%connect(on_press, s)
        call s%canvas%mouseMoveEvent%connect(on_move, s)
        call s%canvas%mouseReleaseEvent%connect(on_release, s)
        call s%canvas%mouseDoubleClickEvent%connect(on_double_click, s)
        call s%modes%triggered%connect(on_mode, s)
        call s%reset_action%triggered%connect(on_reset, s)
        call save%clicked%connect(on_save, s)
        call quit%clicked%connect(on_quit, s)

        call s%status%showMessage('Drag a rectangle on the plot to zoom; use the toolbar to switch to pan')
    end subroutine build_window

    !> Draw the toolbar icons in the palette's button text color, so they suit
    !> a light or dark theme (assumed not to change while the program runs).
    subroutine set_icons(s)
        type(gui_state), intent(inout) :: s
        type(QPalette) :: palette
        type(QColor) :: text
        character(len=7) :: color
        palette = QApplication_palette()
        text = palette%color(QPalette_ButtonText)
        call palette%delete()
        color = text%name()
        call s%zoom_action%setIcon(svg_icon(zoom_shape, color))
        call s%pan_action%setIcon(svg_icon(pan_shape, color))
        call s%reset_action%setIcon(svg_icon(home_shape, color))
    end subroutine set_icons

    !> An icon: a 24 x 24 SVG of `shape`, stroked in `color`.
    function svg_icon(shape, color) result(icon)
        character(len=*), intent(in) :: shape, color
        type(QIcon) :: icon
        type(QSvgRenderer) :: renderer
        renderer = QSvgRenderer('<svg xmlns="http://www.w3.org/2000/svg" viewBox="0 0 24 24" fill="none" ' // &
                                'stroke="' // color // '" stroke-width="1.8" stroke-linecap="round" ' // &
                                'stroke-linejoin="round">' // shape // '</svg>')
        icon = renderer%toIcon(48, 48)   ! drawn at 2x for high-DPI screens
        call renderer%delete()
    end function svg_icon

    !> A flat toolbar-style button showing `action` (its icon, tooltip and checked state).
    function tool_button(action) result(button)
        type(QAction), intent(in) :: action
        type(QToolButton) :: button
        button = QToolButton()
        call button%setDefaultAction(action)
        call button%setAutoRaise(.true.)
        call button%setIconSize(22, 22)
    end function tool_button

end module plot_gui
