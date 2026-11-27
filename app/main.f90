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
