module dat_counters
    !! Numbers that a service shows live: counters, which only grow and have a
    !! rate, and gauges, which say how much there is now. Every thread may
    !! count. Once in a second `counters_tick` notes all of them.
    use, intrinsic :: iso_fortran_env, only: int64
    use fortstd_json_build, only: json_escape_into
    use fortstd_parallel, only: lock_give, lock_t, lock_take
    use fortstd_string, only: builder_t
    implicit none
    private

    public :: counter_new, counter_add, counter_set, counter_value, counters_tick, counters_json, counter_history_json

    integer, parameter, public :: COUNTER = 1, GAUGE = 2
    integer, parameter :: MOST = 256, SECONDS = 600, MINUTES = 1440, RATE_OVER = 5

    type :: count_t
        type(lock_t) :: lock
        character(len=:), allocatable :: name
        integer :: kind = COUNTER
        integer(int64) :: value = 0
        integer(int64) :: seconds(0:SECONDS - 1) = 0, minutes(0:MINUTES - 1) = 0
    end type count_t

    type, public :: counters_t
        private
        integer :: n = 0
        integer(int64) :: ticks = 0
        type(lock_t) :: lock                        ! for `ticks` and what was noted
        type(count_t) :: counts(MOST)
    end type counters_t

contains

    integer function counter_new(counters, name, kind) result(place)
        !! Before other threads count. The program keeps the place that it
        !! gets.
        type(counters_t), intent(inout) :: counters
        character(len=*), intent(in) :: name
        integer, intent(in) :: kind

        if (counters%n == MOST) error stop 'too many counters'
        counters%n = counters%n + 1
        place = counters%n
        counters%counts(place)%name = name
        counters%counts(place)%kind = kind
    end function counter_new

    subroutine counter_add(counters, place, number)
        type(counters_t), intent(inout) :: counters
        integer, intent(in) :: place
        integer(int64), intent(in) :: number

        associate (count => counters%counts(place))
            call lock_take(count%lock)
            count%value = count%value + number
            call lock_give(count%lock)
        end associate
    end subroutine counter_add

    subroutine counter_set(counters, place, number)
        type(counters_t), intent(inout) :: counters
        integer, intent(in) :: place
        integer(int64), intent(in) :: number

        associate (count => counters%counts(place))
            call lock_take(count%lock)
            count%value = number
            call lock_give(count%lock)
        end associate
    end subroutine counter_set

    integer(int64) function counter_value(counters, place) result(number)
        type(counters_t), intent(inout) :: counters
        integer, intent(in) :: place

        associate (count => counters%counts(place))
            call lock_take(count%lock)
            number = count%value
            call lock_give(count%lock)
        end associate
    end function counter_value

    subroutine counters_tick(counters)
        !! Called once in each second.
        type(counters_t), intent(inout) :: counters
        integer(int64) :: value
        integer :: k

        call lock_take(counters%lock)
        counters%ticks = counters%ticks + 1
        do k = 1, counters%n
            value = counter_value(counters, k)
            counters%counts(k)%seconds(modulo(counters%ticks, int(SECONDS, int64))) = value
            if (modulo(counters%ticks, 60_int64) == 0) &
                counters%counts(k)%minutes(modulo(counters%ticks/60, int(MINUTES, int64))) = value
        end do
        call lock_give(counters%lock)
    end subroutine counters_tick

    subroutine counters_json(counters, json)
        !! {"pages":{"value":1200,"rate":17.4},"queue":{"value":3}}
        type(counters_t), intent(inout) :: counters
        character(len=:), allocatable, intent(out) :: json
        type(builder_t) :: text
        character(len=:), allocatable :: name
        character(len=48) :: number
        integer(int64) :: over
        integer :: k

        call lock_take(counters%lock)
        call text%add('{')
        do k = 1, counters%n
            associate (count => counters%counts(k), now => counters%ticks)
                call json_escape_into(count%name, name)
                if (k > 1) call text%add(',')
                write (number, '(i0)') count%seconds(modulo(now, int(SECONDS, int64)))
                call text%add('"'//name//'":{"value":'//trim(number))
                if (count%kind == COUNTER) then
                    over = max(0_int64, min(now - 1, int(RATE_OVER, int64)))      ! what was before the first note has no rate
                    write (number, '(f0.1)') real(count%seconds(modulo(now, int(SECONDS, int64))) - &
                        count%seconds(modulo(now - over, int(SECONDS, int64))), kind(1d0))/max(1_int64, over)
                    if (number(1:1) == '.') number = '0'//number
                    call text%add(',"rate":'//trim(number))
                end if
                call text%add('}')
            end associate
        end do
        call text%add('}')
        call lock_give(counters%lock)
        json = text%buf(:text%n)
    end subroutine counters_json

    subroutine counter_history_json(counters, name, by_minute, json, is_there)
        !! {"step":1,"values":[..]} with the oldest first, of the last 10
        !! minutes by seconds or of the last day by minutes.
        type(counters_t), intent(inout) :: counters
        character(len=*), intent(in) :: name
        logical, intent(in) :: by_minute
        character(len=:), allocatable, intent(out) :: json
        logical, intent(out) :: is_there
        type(builder_t) :: text
        character(len=20) :: number
        integer(int64) :: at, last
        integer :: k

        is_there = .false.
        json = ''
        do k = 1, counters%n
            is_there = counters%counts(k)%name == name
            if (is_there) exit
        end do
        if (.not. is_there) return
        call text%add(merge('{"step":60,"values":[', '{"step":1,"values":[ ', by_minute))
        call lock_take(counters%lock)
        associate (count => counters%counts(k))
            last = counters%ticks
            if (by_minute) last = last/60
            do at = max(1_int64, last - merge(MINUTES, SECONDS, by_minute) + 1), last
                if (by_minute) then
                    write (number, '(i0)') count%minutes(modulo(at, int(MINUTES, int64)))
                else
                    write (number, '(i0)') count%seconds(modulo(at, int(SECONDS, int64)))
                end if
                call text%add(trim(number))
                if (at < last) call text%add(',')
            end do
        end associate
        call lock_give(counters%lock)
        call text%add(']}')
        json = text%buf(:text%n)
    end subroutine counter_history_json

end module dat_counters
