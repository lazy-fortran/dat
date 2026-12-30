module dat_serve_gate
    !! Every request comes through here: the way to its page, who asks, and
    !! what is refused.
    use, intrinsic :: iso_c_binding, only: c_f_pointer, c_ptr
    use, intrinsic :: iso_fortran_env, only: int64
    use dat_access, only: key_who, session_who
    use dat_serve_state
    use fortstd_parallel, only: lock_give, lock_take
    use fortstd_system, only: time_steady
    use fortweb_head, only: same_word
    use fortweb_hub, only: exchange_t
    use fortweb_url, only: url_encode
    implicit none
    private

    public :: gate_answer, gate_early, set_cookie, answer_error, state_of

contains

    integer function state_of(service)
        type(service_t), intent(inout) :: service

        call lock_take(service%lock)
        state_of = service%state
        call lock_give(service%lock)
    end function state_of

    subroutine gate_answer(exchange)
        !! In a loop of the hub.
        type(exchange_t), intent(inout) :: exchange
        type(visit_t) :: visit
        integer :: route

        call come_in(visit, exchange, route)
        if (route == 0) return
        exchange%is_bulk = visit%service%routes(route)%is_bulk
        if (visit%service%routes(route)%in_worker) then
            exchange%later => work_answer
        else
            call visit%service%routes(route)%page(visit, exchange)
        end if
    end subroutine gate_answer

    subroutine work_answer(exchange)
        !! In a worker. Who asks is looked up again, which costs less than to
        !! carry it along.
        type(exchange_t), intent(inout) :: exchange
        type(visit_t) :: visit
        integer :: route

        call come_in(visit, exchange, route)
        if (route > 0) call visit%service%routes(route)%page(visit, exchange)
    end subroutine work_answer

    subroutine gate_early(exchange)
        !! Before the body arrives, so that nobody sends much for nothing.
        type(exchange_t), intent(inout) :: exchange
        type(visit_t) :: visit
        integer :: route

        call come_in(visit, exchange, route)
        if (route == 0) then
            if (exchange%status < 400) exchange%status = 401        ! instead of the way to the login
            return
        end if
        exchange%lines = ''
        associate (own => visit%service%routes(route))
            exchange%most_body = own%most_body
            if (associated(own%early)) call own%early(visit, exchange)
        end associate
    end subroutine gate_early

    subroutine come_in(visit, exchange, route)
        !! `route` is 0 if the answer is there already.
        type(visit_t), intent(out) :: visit
        type(exchange_t), intent(inout) :: exchange
        integer, intent(out) :: route
        logical :: has_other_method

        call c_f_pointer(exchange%context, visit%service)
        exchange%lines = ''
        call exchange%set('X-Content-Type-Options', 'nosniff')
        call exchange%set('X-Frame-Options', 'DENY')
        call exchange%set('Referrer-Policy', 'same-origin')
        route = 0
        if (exchange%path == '/health' .or. exchange%path == '/ready') then
            call answer_health(visit%service, exchange)
            return
        end if
        if (state_of(visit%service) == STARTING) then
            call exchange%set('Retry-After', '1')
            call answer_error(exchange, 503, 'the service is starting')
            return
        end if
        call find_route(visit%service, exchange, route, has_other_method)
        if (route == 0) then
            call answer_error(exchange, merge(405, 404, has_other_method), &
                trim(merge('not possible here', 'not found        ', has_other_method)))
            return
        end if
        call find_address(visit, exchange)
        call let_in(visit, exchange, route)
    end subroutine come_in

    subroutine answer_health(service, exchange)
        !! /health is good while the program runs, also at its start, so that
        !! nobody starts it again. /ready says whether to send people here.
        type(service_t), intent(inout) :: service
        type(exchange_t), intent(inout) :: exchange
        character(len=20) :: seconds
        character(len=8), parameter :: NAMES(3) = [character(len=8) :: 'starting', 'ready', 'stopping']
        integer :: state

        state = state_of(service)
        write (seconds, '(i0)') (time_steady() - service%started)/1000000000
        call exchange%set('Cache-Control', 'no-store')
        call exchange%reply(merge(200, 503, state == READY .or. exchange%path == '/health'), 'application/json', &
            '{"status":"'//trim(NAMES(state))//'","name":"'//service%name//'","version":"'//service%version// &
            '","seconds":'//trim(seconds)//'}')
    end subroutine answer_health

    subroutine find_route(service, exchange, route, has_other_method)
        !! That with the longest path, and an exact one before others.
        type(service_t), intent(in) :: service
        type(exchange_t), intent(in) :: exchange
        integer, intent(out) :: route
        logical, intent(out) :: has_other_method
        integer :: k, longest, n
        logical :: fits

        route = 0
        longest = -1
        has_other_method = .false.
        do k = 1, service%n_routes
            associate (own => service%routes(k), path => exchange%path)
                n = len(own%path)
                if (len(path) < n .or. n < longest) cycle
                if (path(:n) /= own%path) cycle
                fits = len(path) == n .or. own%is_open_end
                if (.not. fits .or. (n == longest .and. own%is_open_end)) cycle
                if (.not. exchange%asks(own%method)) then
                    has_other_method = .true.
                    cycle
                end if
                longest = n
                route = k
            end associate
        end do
    end subroutine find_route

    subroutine find_address(visit, exchange)
        !! A proxy on this computer adds the address of its client at the end
        !! of what the client has written itself.
        type(visit_t), intent(inout) :: visit
        type(exchange_t), intent(in) :: exchange
        character(len=:), allocatable :: list
        integer :: comma

        visit%address = exchange%address
        if (.not. visit%service%has_proxy) return
        if (index(visit%address, '127.') /= 1 .and. visit%address /= '::1') return
        call exchange%header('X-Forwarded-For', list)
        comma = index(list, ',', back=.true.)
        if (len_trim(list(comma + 1:)) > 0) visit%address = trim(adjustl(list(comma + 1:)))
    end subroutine find_address

    subroutine let_in(visit, exchange, route)
        !! Who asks, and whether this one may.
        type(visit_t), intent(inout) :: visit
        type(exchange_t), intent(inout) :: exchange
        integer, intent(inout) :: route
        character(len=:), allocatable :: text, role
        logical :: is_there

        visit%token = ''
        visit%rest = exchange%path(len(visit%service%routes(route)%path) + 1:)
        role = visit%service%routes(route)%role
        call exchange%header('Authorization', text, is_there)
        if (is_there) then
            if (len(text) > 7) then
                if (same_word(text(:7), 'bearer ')) text = trim(adjustl(text(8:)))
            end if
            call key_who(visit%service%accounts, text, visit%who)
        else
            call find_cookie(visit%service, exchange, visit%token)
            call session_who(visit%service%accounts, visit%token, visit%who)
            if (visit%who%name == '') visit%token = ''
            ! a browser sends the cookie along with requests that other sites make
            if (.not. exchange%asks('GET')) then
                if (is_foreign(visit%service, exchange)) then
                    call answer_error(exchange, 403, 'a request of another site')
                    route = 0
                    return
                end if
            end if
        end if
        if (role == '' .or. (role == '*' .and. visit%who%name /= '') .or. visit%who%has(role)) return
        route = 0
        if (visit%who%name /= '') then
            call answer_error(exchange, 403, 'not allowed')
            return
        end if
        call exchange%header('Accept', text)
        if (exchange%asks('GET') .and. index(text, 'text/html') > 0 .and. allocated(visit%service%login_path)) then
            call url_encode(exchange%head_text(exchange%head%target%first:exchange%head%target%last), text)
            call exchange%set('Location', visit%service%login_path//'?next='//text)
            call exchange%set('Cache-Control', 'no-store')
            exchange%status = 303
        else
            call answer_error(exchange, 401, 'a login is needed')
        end if
    end subroutine let_in

    logical function is_foreign(service, exchange)
        !! Browsers say where a request comes from. Other programs do not, and
        !! nobody can make them send a cookie either.
        type(service_t), intent(in) :: service
        type(exchange_t), intent(in) :: exchange
        character(len=:), allocatable :: site, origin, host
        integer :: mark
        logical :: is_there

        is_foreign = .false.
        call exchange%header('Origin', origin, is_there)
        if (is_there) then
            if (allocated(service%origin)) then
                is_foreign = origin /= service%origin
            else
                call exchange%header('Host', host)
                mark = index(origin, '://')
                is_foreign = mark == 0 .or. len(host) == 0 .or. origin(mark + 3:) /= host
            end if
            return
        end if
        call exchange%header('Sec-Fetch-Site', site, is_there)
        if (is_there) is_foreign = site /= 'same-origin' .and. site /= 'none'
    end function is_foreign

    ! cookies

    pure subroutine cookie_name(service, name)
        !! Browsers take a name with __Host- only from https and for this host
        !! alone.
        type(service_t), intent(in) :: service
        character(len=:), allocatable, intent(out) :: name

        name = service%name//'-session'
        if (service%is_secure) name = '__Host-'//name
    end subroutine cookie_name

    subroutine find_cookie(service, exchange, value)
        type(service_t), intent(in) :: service
        type(exchange_t), intent(in) :: exchange
        character(len=:), allocatable, intent(out) :: value
        character(len=:), allocatable :: list, name
        integer :: first, last

        value = ''
        call exchange%header('Cookie', list)
        if (len(list) == 0) return
        call cookie_name(service, name)
        name = name//'='
        first = 1
        do while (first <= len(list))
            last = first + index(list(first:)//';', ';') - 2
            associate (cookie => list(first:last))
                if (index(adjustl(cookie), name) == 1) value = trim(cookie(index(cookie, name) + len(name):))
            end associate
            first = last + 2
        end do
    end subroutine find_cookie

    subroutine set_cookie(service, exchange, token)
        !! No script can read it. Without a token it is taken away.
        type(service_t), intent(in) :: service
        type(exchange_t), intent(inout) :: exchange
        character(len=*), intent(in) :: token
        character(len=:), allocatable :: name, text

        call cookie_name(service, name)
        text = name//'='//token//'; Path=/; HttpOnly; SameSite=Lax; Max-Age='//trim(merge('15552000', '0       ', &
            len(token) > 0))
        if (service%is_secure) text = text//'; Secure'
        call exchange%set('Set-Cookie', text)
    end subroutine set_cookie

    subroutine answer_error(exchange, status, text)
        type(exchange_t), intent(inout) :: exchange
        integer, intent(in) :: status
        character(len=*), intent(in) :: text

        call exchange%set('Cache-Control', 'no-store')
        call exchange%reply(status, 'application/json', '{"error":"'//text//'"}')
    end subroutine answer_error

end module dat_serve_gate
