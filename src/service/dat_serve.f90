module dat_serve
    !! A service for programs that add their own pages and tasks to it:
    !!
    !!     call serve_page(service, 'GET', '/', page_home)
    !!     call serve_page(service, 'GET', '/search', page_search, role='reader', in_worker=.true.)
    !!     call serve_open(service, 'example', '1.0', settings, status)
    !!     ...                                     ! what takes long before it can answer
    !!     call serve_work(service, work, step, c_null_ptr, status)
    !!     call serve_run(service, status)         ! until somebody stops the program
    !!
    !! From `serve_open` on /health answers, also while the program still
    !! starts. All other addresses answer from `serve_run` on.
    use, intrinsic :: iso_c_binding, only: c_loc, c_ptr
    use, intrinsic :: iso_fortran_env, only: error_unit, int64
    use dat_accounts, only: account_invite, accounts_empty, accounts_keep, accounts_open
    use dat_claims, only: claims_keep, claims_open
    use dat_counters
    use dat_sealed_vault, only: sealed_vault_open
    use dat_secrets, only: TOKEN_LENGTH
    use dat_serve_accounts
    use dat_serve_gate
    use dat_serve_state
    use dat_settings, only: setting_flag, setting_number, setting_text, settings_t
    use dat_vault, only: vault_t
    use dat_work, only: work_press, work_start, work_step, work_stop, work_t
    use fortstd_json_build, only: json_escape_into
    use fortstd_parallel, only: lock_give, lock_take
    use fortstd_service, only: service_begin, service_end, service_ready, service_tell
    use fortstd_status, only: status_t
    use fortstd_system, only: file_exists, file_remove, file_write_all, folder_create, folder_exists, system_stop_requested, &
        time_now, time_sleep, time_steady
    use fortweb_hub, only: exchange_t, hub_close, hub_numbers, hub_open, hub_tell, web_delay, web_limits_t, web_numbers_t
    implicit none
    private

    public :: serve_page, serve_open, serve_work, serve_run, serve_stop, serve_event, serve_close
    public :: service_t, visit_t, exchange_t, page_work, answer_error, field

    integer(int64), parameter :: SECOND = 1000000000
    ! places in service%counts
    integer, parameter :: REQUESTS = 1, CONNECTIONS = 2, RECEIVED = 3, SENT = 4, DELAY = 5, WAITING = 6

contains

    subroutine serve_page(service, method, path, page, role, in_worker, most_body, early, is_bulk)
        !! Before `serve_open`. A path with "*" at its end also stands for all
        !! that begin like it. Everybody may see the page without a role,
        !! whoever has a login for "*". A page that waits for a disk or
        !! computes needs `in_worker`. `early` is called before the body
        !! arrives, and can take it in pieces with `exchange%flow`.
        !! Nobody waits for an answer that `is_bulk`, so that work in the
        !! background does not make way for it.
        type(service_t), intent(inout) :: service
        character(len=*), intent(in) :: method, path
        procedure(page_work) :: page
        character(len=*), intent(in), optional :: role
        logical, intent(in), optional :: in_worker, is_bulk
        integer(int64), intent(in), optional :: most_body
        procedure(page_work), optional :: early
        type(route_t), allocatable :: more(:)
        integer :: n

        if (.not. allocated(service%routes)) allocate (service%routes(64))
        if (service%n_routes == size(service%routes)) then
            allocate (more(2*service%n_routes))
            more(:service%n_routes) = service%routes
            call move_alloc(more, service%routes)
        end if
        service%n_routes = service%n_routes + 1
        associate (route => service%routes(service%n_routes))
            n = len(path)
            route%is_open_end = path(n:n) == '*'
            if (route%is_open_end) n = n - 1
            route%method = method
            route%path = path(:n)
            route%role = ''
            if (present(role)) route%role = role
            if (present(in_worker)) route%in_worker = in_worker
            if (present(is_bulk)) route%is_bulk = is_bulk
            if (present(most_body)) route%most_body = most_body
            route%page => page
            if (present(early)) route%early => early
        end associate
    end subroutine serve_page

    subroutine serve_open(service, name, version, settings, status, context, vault)
        !! `name` has small letters, digits and hyphens. `context` is for the
        !! pages. Accounts lie in the folder of the setting `data`, unless
        !! there is a `vault`.
        type(service_t), intent(inout), target :: service
        character(len=*), intent(in) :: name, version
        type(settings_t), intent(inout) :: settings
        type(status_t), intent(out) :: status
        type(c_ptr), intent(in), optional :: context
        class(vault_t), intent(in), target, optional :: vault
        type(web_limits_t) :: limits
        character(len=:), allocatable :: address
        integer :: port, loops, workers

        service%name = name
        service%version = version
        service%started = time_steady()
        if (present(context)) service%context = context
        call service_begin(name, status)
        if (.not. status%ok()) return
        call read_settings(service, settings)
        call setting_text(settings, 'address', '127.0.0.1', address)
        port = int(setting_number(settings, 'port', 8080_int64, 0_int64, 65535_int64))
        loops = int(setting_number(settings, 'loops', 4_int64, 1_int64, 64_int64))
        workers = int(setting_number(settings, 'workers', 16_int64, 1_int64, 1024_int64))
        limits%guests = int(setting_number(settings, 'connections', 20000_int64, 10_int64, 1000000_int64))
        call own_pages(service)
        call own_counters(service)
        call hub_open(service%hub, gate_answer, status, port=port, address=address, context=c_loc(service), &
            limits=limits, loops=loops, workers=workers, early=gate_early)
        if (.not. status%ok()) return
        call service_tell('starting')
        call open_vault(service, settings, status, vault)
        if (status%ok()) call accounts_open(service%accounts, service%vault, status)
        if (status%ok()) call claims_open(service%claims, service%vault, status, &
            int(setting_number(settings, 'longest-claim', 60_int64, 1_int64, 86400_int64)))
        if (status%ok()) call invite_first(service, status)
        if (.not. status%ok()) call serve_close(service)
    end subroutine serve_open

    subroutine read_settings(service, settings)
        type(service_t), intent(inout) :: service
        type(settings_t), intent(inout) :: settings
        character(len=:), allocatable :: text

        call setting_text(settings, 'data', '.', service%data)
        call setting_text(settings, 'origin', '', text)
        if (len(text) > 0) service%origin = text
        service%is_secure = setting_flag(settings, 'https', index(text, 'https://') == 1)
        service%has_proxy = setting_flag(settings, 'proxy', .false.)
        call setting_text(settings, 'login-path', '/login', service%login_path)
        service%late = setting_number(settings, 'late-milliseconds', 50_int64, 1_int64, 100000_int64)*1000000
        service%patience = setting_number(settings, 'patience', 10_int64, 0_int64, 3600_int64)*SECOND
    end subroutine read_settings

    subroutine own_pages(service)
        type(service_t), intent(inout) :: service
        character(len=*), parameter :: ADMIN = 'admin'

        call serve_page(service, 'POST', '/api/login', page_login, in_worker=.true.)
        call serve_page(service, 'POST', '/api/logout', page_logout, in_worker=.true.)
        call serve_page(service, 'GET', '/api/me', page_me)
        call serve_page(service, 'POST', '/api/accept', page_accept, in_worker=.true.)
        call serve_page(service, 'POST', '/api/password', page_password, '*', in_worker=.true.)
        call serve_page(service, 'GET', '/api/keys', page_keys, '*')
        call serve_page(service, 'POST', '/api/keys', page_new_key, '*', in_worker=.true.)
        call serve_page(service, 'DELETE', '/api/keys/*', page_drop_key, '*', in_worker=.true.)
        call serve_page(service, 'GET', '/api/users', page_users, ADMIN, in_worker=.true.)
        call serve_page(service, 'POST', '/api/users/*', page_change_user, ADMIN, in_worker=.true.)
        call serve_page(service, 'DELETE', '/api/users/*', page_drop_user, ADMIN, in_worker=.true.)
        call serve_page(service, 'GET', '/api/invitations', page_invitations, ADMIN)
        call serve_page(service, 'POST', '/api/invitations', page_invite, ADMIN, in_worker=.true.)
        call serve_page(service, 'GET', '/api/counters', page_counters, ADMIN)
        call serve_page(service, 'GET', '/api/counters/*', page_history, ADMIN)
        call serve_page(service, 'GET', '/api/events', page_events, ADMIN)
        call serve_page(service, 'GET', '/api/live', page_live, ADMIN)
    end subroutine own_pages

    subroutine own_counters(service)
        type(service_t), intent(inout) :: service

        service%counts(REQUESTS) = counter_new(service%counters, 'requests', COUNTER)
        service%counts(CONNECTIONS) = counter_new(service%counters, 'connections', GAUGE)
        service%counts(RECEIVED) = counter_new(service%counters, 'bytes received', COUNTER)
        service%counts(SENT) = counter_new(service%counters, 'bytes sent', COUNTER)
        service%counts(DELAY) = counter_new(service%counters, 'microseconds of the slowest 1 %', GAUGE)
        service%counts(WAITING) = counter_new(service%counters, 'requests waiting', GAUGE)
    end subroutine own_counters

    subroutine open_vault(service, settings, status, vault)
        type(service_t), intent(inout) :: service
        type(settings_t), intent(inout) :: settings
        type(status_t), intent(out) :: status
        class(vault_t), intent(in), target, optional :: vault
        character(len=:), allocatable :: key

        call setting_text(settings, 'key', service%data//'/accounts.key', key)
        if (present(vault)) then
            service%vault => vault
            return
        end if
        if (.not. folder_exists(service%data)) call folder_create(service%data, status, permissions=int(o'700'))
        if (.not. status%ok()) return
        allocate (service%own_vault)
        call sealed_vault_open(service%own_vault, service%data//'/accounts', key, status)
        service%vault => service%own_vault
    end subroutine open_vault

    subroutine invite_first(service, status)
        !! Whoever can read the folder of the service may be the first
        !! administrator. The log only says where the invitation is.
        type(service_t), intent(inout) :: service
        type(status_t), intent(out) :: status
        type(status_t) :: ignored
        character(len=TOKEN_LENGTH) :: token

        if (.not. associated(service%own_vault)) return
        if (.not. accounts_empty(service%accounts)) then
            if (file_exists(service%data//'/first-invitation')) &
                call file_remove(service%data//'/first-invitation', ignored)
            return
        end if
        call account_invite(service%accounts, 'admin', 7*86400_int64, token, status)
        if (.not. status%ok()) return
        call file_write_all(service%data//'/first-invitation', token//new_line('a'), status, permissions=int(o'600'))
        if (status%ok()) call serve_event(service, 'nobody has an account, '//service%data// &
            '/first-invitation has the token for the first administrator')
    end subroutine invite_first

    subroutine serve_event(service, text)
        !! Something that people should know. It goes to the log, to the list of
        !! events and to all who look at it.
        type(service_t), intent(inout) :: service
        character(len=*), intent(in) :: text
        character(len=:), allocatable :: safe
        character(len=20) :: seconds
        integer(int64) :: now

        now = time_now()/SECOND
        call lock_take(service%lock)
        service%n_events = service%n_events + 1
        service%events(modulo(service%n_events, EVENTS_KEPT))%time = now
        service%events(modulo(service%n_events, EVENTS_KEPT))%text = text
        write (error_unit, '(a)') text
        flush (error_unit)                 ! else a log gets it when the program ends, or never
        call lock_give(service%lock)
        call json_escape_into(text, safe)
        write (seconds, '(i0)') now
        call hub_tell(service%hub, 'live', '{"time":'//trim(seconds)//',"text":"'//safe//'"}', name='event')
    end subroutine serve_event

    subroutine serve_work(service, work, step, context, status, threads, share)
        !! Work in the background, which gets less time while answers are late.
        !! `work` has to stay where it is. `serve_close` stops it.
        type(service_t), intent(inout) :: service
        type(work_t), intent(inout), target :: work
        procedure(work_step) :: step
        type(c_ptr), intent(in) :: context
        type(status_t), intent(out) :: status
        integer, intent(in), optional :: threads
        real, intent(in), optional :: share

        if (service%n_works == size(service%works)) error stop 'too many kinds of work'
        call work_start(work, step, context, status, threads, share)
        if (.not. status%ok()) return
        service%n_works = service%n_works + 1
        service%works(service%n_works)%work => work
    end subroutine serve_work

    subroutine serve_run(service, status)
        !! Answers until the system or a person stops the program, then lets
        !! all threads end. An error of the vault is told as an event, and the
        !! next second tries again.
        type(service_t), intent(inout), target :: service
        type(status_t), intent(out) :: status
        type(web_numbers_t) :: before, now
        type(status_t) :: kept
        integer(int64) :: next, ticks
        logical :: was_kept

        call set_state(service, READY)
        call service_ready('ready')
        was_kept = .true.
        ticks = 0
        next = time_steady()
        do while (.not. shall_stop(service))
            if (time_steady() < next) then
                call time_sleep(min(SECOND/20, max(1_int64, next - time_steady())))
                cycle
            end if
            next = max(next + SECOND, time_steady())
            ticks = ticks + 1
            call hub_numbers(service%hub, now)
            call tell_numbers(service, before, now)
            before = now
            if (modulo(ticks, 5_int64) == 0) then
                call claims_keep(service%claims)
                call accounts_keep(service%accounts, kept, sessions_too=.true.)
                if (was_kept .and. .not. kept%ok()) call serve_event(service, 'accounts are not stored: '//kept%message)
                was_kept = kept%ok()
            end if
        end do
        call serve_close(service, status)
    end subroutine serve_run

    logical function shall_stop(service)
        type(service_t), intent(inout) :: service

        call lock_take(service%lock)
        shall_stop = service%is_ending
        call lock_give(service%lock)
        if (.not. shall_stop) shall_stop = system_stop_requested()
    end function shall_stop

    subroutine serve_stop(service)
        !! Every thread may call this, so that `serve_run` returns.
        type(service_t), intent(inout) :: service

        call lock_take(service%lock)
        service%is_ending = .true.
        call lock_give(service%lock)
    end subroutine serve_stop

    subroutine tell_numbers(service, before, now)
        type(service_t), intent(inout) :: service
        type(web_numbers_t), intent(in) :: before, now
        type(web_numbers_t) :: lately
        character(len=:), allocatable :: json
        integer(int64) :: slowest
        integer :: k

        lately%delays = now%delays - before%delays
        slowest = web_delay(lately, 0.99)
        associate (counts => service%counts)
            call counter_set(service%counters, counts(REQUESTS), now%requests)
            call counter_set(service%counters, counts(CONNECTIONS), now%guests)
            call counter_set(service%counters, counts(RECEIVED), now%received)
            call counter_set(service%counters, counts(SENT), now%sent)
            call counter_set(service%counters, counts(DELAY), slowest/1000)
            call counter_set(service%counters, counts(WAITING), now%waiting)
        end associate
        call counters_tick(service%counters)
        if (now%followers > 0) then
            call counters_json(service%counters, json)
            call hub_tell(service%hub, 'live', json, name='counters')
        end if
        do k = 1, service%n_works
            call work_press(service%works(k)%work, slowest > service%late)
        end do
    end subroutine tell_numbers

    subroutine set_state(service, state)
        type(service_t), intent(inout) :: service
        integer, intent(in) :: state

        call lock_take(service%lock)
        service%state = state
        call lock_give(service%lock)
    end subroutine set_state

    subroutine serve_close(service, status)
        !! Work first, so that it can still tell something, then the answers,
        !! and the accounts at the end.
        type(service_t), intent(inout) :: service
        type(status_t), intent(out), optional :: status
        type(status_t) :: kept
        integer :: k

        call set_state(service, STOPPING)
        call service_tell('stopping')
        do k = 1, service%n_works
            call work_stop(service%works(k)%work)
        end do
        service%n_works = 0
        call hub_close(service%hub, service%patience)
        if (associated(service%vault) .and. allocated(service%accounts%users)) &
            call accounts_keep(service%accounts, kept, sessions_too=.true.)
        if (present(status)) status = kept
        if (associated(service%own_vault)) deallocate (service%own_vault)
        service%vault => null()
    end subroutine serve_close

end module dat_serve
