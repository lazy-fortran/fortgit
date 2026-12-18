program main
    !! fortgit [--tui | --gui] [directory]
    use, intrinsic :: iso_fortran_env, only: error_unit
    use fortui
    use fortui_backends, only: ui_init
    use fortgit_app
    implicit none
    character(len=4096) :: arg, dir
    character(len=16) :: backend
    integer :: k, stat

    backend = 'auto'
    dir = '.'
    do k = 1, command_argument_count()
        call get_command_argument(k, arg)
        select case (arg)
        case ('--tui')
            backend = 'tui'
        case ('--gui')
            backend = 'gui'
        case ('-h', '--help')
            print '(a)', 'usage: fortgit [--tui | --gui] [directory]'
            stop
        case default
            dir = arg
        end select
    end do
    if (.not. app_open(trim(dir))) then
        write(error_unit, '(a)') 'fortgit: not in a git repository: ' // trim(dir)
        error stop 1
    end if
    call ui_init(trim(backend), 1200, 760, 'fortgit - ' // app_repo(), stat=stat)
    if (stat /= 0) error stop 1
    do while (.not. ui_should_close())
        call ui_frame_begin()
        call app_frame()
        call ui_present()
    end do
    call app_close()
    call ui_shutdown()
end program main
