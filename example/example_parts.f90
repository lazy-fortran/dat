module example_parts
    !! What the example adds to the service: pages, and a task that writes to
    !! the disk all the time.
    use, intrinsic :: iso_c_binding, only: c_ptr
    use, intrinsic :: iso_fortran_env, only: int64
    use dat_counters, only: counter_add, counter_new, COUNTER
    use dat_serve
    use dat_work, only: work_t
    use example_pages
    use fortstd_status, only: status_t
    use fortstd_system, only: file_open, file_sync, file_t, file_write_at, CREATE_OR_EMPTY, OPEN_WRITE
    use fortweb_static, only: assets_add, assets_reply, web_assets_t
    implicit none
    private

    public :: example_open, write_some, service, work

    integer(int64), parameter :: BLOCK = 1048576, LARGEST = 1024*BLOCK

    type(service_t), target, save :: service
    type(work_t), target, save :: work
    type(web_assets_t), save :: assets
    type(file_t), save :: file
    integer, save :: blocks = 0
    integer(int64), save :: n = 0
    character(len=:), allocatable, save :: content

contains

    subroutine example_open()
        !! Before the service opens.
        call assets_add(assets, '/', home_page, kind='text/html; charset=utf-8')
        call assets_add(assets, '/login', login_page, kind='text/html; charset=utf-8')
        call assets_add(assets, '/script.js', script)
        call assets_add(assets, '/style.css', style)
        call assets_add(assets, '/static/10k', repeat('0123456789abcde'//new_line('a'), 640), kind='application/octet-stream')
        call serve_page(service, 'GET', '/', page_asset, role='*')
        call serve_page(service, 'GET', '/login', page_asset)
        call serve_page(service, 'GET', '/script.js', page_asset)
        call serve_page(service, 'GET', '/style.css', page_asset)
        call serve_page(service, 'GET', '/static/*', page_asset)
        call serve_page(service, 'GET', '/hello', page_hello, role='*')
        call serve_page(service, 'GET', '/worker', page_hello, role='*', in_worker=.true.)
        blocks = counter_new(service%counters, 'bytes written', COUNTER)
    end subroutine example_open

    subroutine page_asset(visit, exchange)
        type(visit_t), intent(inout) :: visit
        type(exchange_t), intent(inout) :: exchange

        associate (unused => visit); end associate
        call exchange%set('Content-Security-Policy', "default-src 'self'; frame-ancestors 'none'")
        call assets_reply(assets, exchange)
    end subroutine page_asset

    subroutine page_hello(visit, exchange)
        type(visit_t), intent(inout) :: visit
        type(exchange_t), intent(inout) :: exchange

        call exchange%reply(200, 'text/plain; charset=utf-8', 'hello '//visit%who%name)
    end subroutine page_hello

    recursive subroutine write_some(context, thread, has_more)
        !! 1 MiB, and after 64 of them it waits for the disk.
        type(c_ptr), intent(in) :: context
        integer, intent(in) :: thread
        logical, intent(out) :: has_more
        type(status_t) :: status

        associate (unused => context, unused_too => thread); end associate
        if (.not. allocated(content)) then
            content = repeat('some text that is written again and again ', int(BLOCK/42) + 1)
            call file_open(file, service%data//'/written', OPEN_WRITE, status, CREATE_OR_EMPTY)
        end if
        call file_write_at(file, modulo(n*BLOCK, LARGEST), content, BLOCK, status)
        n = n + 1
        if (modulo(n, 64_int64) == 0) call file_sync(file, status)
        call counter_add(service%counters, blocks, BLOCK)
        has_more = status%ok()
    end subroutine write_some

end module example_parts
