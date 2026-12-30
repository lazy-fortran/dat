program example
    !! A service with a login, a page that needs it, and live numbers.
    !!
    !!     example SETTINGS
    !!
    !! The file SETTINGS may be empty. `data = FOLDER` says where the accounts
    !! lie, and `write = no` leaves the task out that writes all the time.
    use, intrinsic :: iso_c_binding, only: c_null_ptr
    use, intrinsic :: iso_fortran_env, only: error_unit
    use dat_serve, only: serve_open, serve_run, serve_work
    use dat_settings, only: setting_flag, settings_check, settings_read, settings_t
    use example_parts
    use fortstd_service, only: service_end
    use fortstd_status, only: status_t
    implicit none
    type(settings_t) :: settings
    type(status_t) :: status
    character(len=1000) :: file
    logical :: writes

    call get_command_argument(1, file)
    call settings_read(settings, trim(file), status)
    call end_with(status)
    call example_open()
    call serve_open(service, 'example', '1.0', settings, status)
    call end_with(status)
    writes = setting_flag(settings, 'write', .true.)
    call settings_check(settings, status)
    call end_with(status)
    if (writes) call serve_work(service, work, write_some, c_null_ptr, status)
    call end_with(status)
    call serve_run(service, status)
    call end_with(status)
    call service_end(0)

contains

    subroutine end_with(status)
        type(status_t), intent(in) :: status

        if (status%ok()) return
        write (error_unit, '(a)') status%message
        call service_end(1)
        stop 1, quiet=.true.
    end subroutine end_with
end program example
