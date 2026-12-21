module office_api
    !! fortoffice's local API, for outside agents (MCP, scripts, C): HTTP on
    !! 127.0.0.1 at a free port, only with the token that the file `api` in
    !! the settings folder holds next to the port (readable by the user
    !! alone). The window serves it while the setting `api` is `on`. Every
    !! window also leaves its port and token in `windows/PORT`, so an agent
    !! finds the window that holds a given file among several.
    use iso_c_binding, only: c_int, c_long, c_char, c_funptr
    use fortui, only: ui_waker
    use fortstd, only: read_file, status_t
    use office_prefs, only: settings_dir
    use fortui_files, only: file_entry_t, file_list
    implicit none
    private

    public :: api_open, api_take, api_answer, api_address, api_windows, api_forget, api_quiet

    type, public :: api_request_t
        character(len=:), allocatable :: method, path, query, body
        logical :: authorised = .false.
        integer :: client = -1
    end type api_request_t

    integer, save :: listening = -1
    ! a thread wakes the event loop when a client connects or sends
    logical, save :: watched = .false.
    character(len=32), save :: token = ""
    ! a client whose request is still arriving: its socket, the bytes so
    ! far, since when
    integer, save :: pending = -1
    character(len=:), allocatable, save :: got
    double precision, save :: since = 0.0d0

    interface
        integer(c_int) function c_listen(port) bind(C, name="fortoffice_listen")
            import :: c_int
            integer(c_int), intent(out) :: port
        end function c_listen
        integer(c_int) function c_accept(fd) bind(C, name="fortoffice_accept")
            import :: c_int
            integer(c_int), value :: fd
        end function c_accept
        integer(c_long) function c_read(c, buf, cap) bind(C, name="fortoffice_read")
            import :: c_int, c_long, c_char
            integer(c_int), value :: c
            character(kind=c_char), intent(out) :: buf(*)
            integer(c_long), value :: cap
        end function c_read
        integer(c_int) function c_watch(fd, wake) bind(C, name="fortoffice_watch")
            import :: c_int, c_funptr
            integer(c_int), value :: fd
            type(c_funptr), value :: wake
        end function c_watch
        subroutine c_arm(client) bind(C, name="fortoffice_arm")
            import :: c_int
            integer(c_int), value :: client
        end subroutine c_arm
        subroutine c_answer(client, text, n) bind(C, name="fortoffice_answer")
            import :: c_int, c_long, c_char
            integer(c_int), value :: client
            character(kind=c_char), intent(in) :: text(*)
            integer(c_long), value :: n
        end subroutine c_answer
    end interface

contains

    logical function api_open() result(ok)
        !! Listening, with a fresh token in the `api` file; false when no
        !! socket could be had.
        integer(c_int) :: port
        integer :: k, u, ios
        real :: r
        ok = listening >= 0
        if (ok) return
        listening = c_listen(port)
        ok = listening >= 0
        if (.not. ok) return
        watched = c_watch(listening, ui_waker()) == 0
        do k = 1, len(token)
            call random_number(r)
            token(k:k) = "0123456789abcdef"(1 + int(16.0 * r):1 + int(16.0 * r))
        end do
        call execute_command_line("umask 077 && mkdir -p '" // settings_dir() // "' && : > '" // &
            settings_dir() // "/api'", exitstat=ios)
        open (newunit=u, file=settings_dir() // "/api", status="replace", action="write", iostat=ios)
        if (ios == 0) then
            write (u, '(i0,1x,a)') port, token
            close (u)
        end if
        call execute_command_line("umask 077 && mkdir -p '" // settings_dir() // "/windows' && : > '" // &
            settings_dir() // "/windows/" // itoa(int(port)) // "'", exitstat=ios)
        open (newunit=u, file=settings_dir() // "/windows/" // itoa(int(port)), status="replace", action="write", &
            iostat=ios)
        if (ios == 0) then
            write (u, '(i0,1x,a)') port, token
            close (u)
        end if
    end function api_open

    subroutine api_windows(urls, keys, files)
        !! The API address and token of every window that left them (some
        !! may be gone), and the files they are in.
        character(len=64), allocatable, intent(out) :: urls(:), keys(:)
        character(len=512), allocatable, intent(out) :: files(:)
        type(file_entry_t), allocatable :: entries(:)
        character(len=:), allocatable :: message, url, key
        logical :: ok
        integer :: k
        call file_list(settings_dir() // "/windows", entries, message, hidden=.false.)
        allocate (urls(0), keys(0), files(0))
        if (.not. allocated(entries)) return
        do k = 1, size(entries)
            if (entries(k)%directory) cycle
            call address_in(settings_dir() // "/windows/" // entries(k)%name, url, key, ok)
            if (.not. ok) cycle
            urls = [character(len=64) :: urls, url]
            keys = [character(len=64) :: keys, key]
            files = [character(len=512) :: files, settings_dir() // "/windows/" // entries(k)%name]
        end do
    end subroutine api_windows

    subroutine api_forget(file)
        !! The address file of a window that is gone, removed.
        character(*), intent(in) :: file
        integer :: u, ios
        open (newunit=u, file=file, status="old", iostat=ios)
        if (ios == 0) close (u, status="delete")
    end subroutine api_forget

    logical function api_take(req, now) result(ready)
        !! A request that has arrived whole, if there is one: its method, path,
        !! query and body, and whether it carries the token. Nothing waits:
        !! a request still arriving is read on in later calls (two seconds at
        !! most). The watching thread looks on from here.
        type(api_request_t), intent(out) :: req
        double precision, intent(in) :: now
        ready = take(req, now)
        if (watched) call c_arm(int(pending, c_int))
    end function api_take

    logical function api_quiet()
        !! Nothing to look at until the watching thread wakes the event loop:
        !! no request is arriving (else the caller looks again soon).
        api_quiet = watched .and. pending < 0
    end function api_quiet

    logical function take(req, now) result(ready)
        type(api_request_t), intent(out) :: req
        double precision, intent(in) :: now
        character(len=65536) :: buf
        integer(c_long) :: n
        integer :: eol, sp1, sp2, q, head, length, cl, ios
        character(len=:), allocatable :: line, text
        ready = .false.
        if (listening < 0) return
        if (pending < 0) then
            pending = c_accept(listening)
            if (pending < 0) return
            got = ""
            since = now
        end if
        do
            n = c_read(int(pending, c_int), buf, int(len(buf), c_long))
            if (n <= 0) exit
            got = got // buf(1:n)
        end do
        head = index(got, achar(13) // achar(10) // achar(13) // achar(10))
        length = 0
        if (head > 0) then
            cl = index(got(1:head), "Content-Length: ")
            if (cl == 0) cl = index(got(1:head), "content-length: ")
            if (cl > 0) then
                read (got(cl + 16:index(got(cl:), achar(13)) + cl - 2), *, iostat=ios) length
                if (ios /= 0) length = 0
            end if
        end if
        if (head == 0 .or. len(got) < head + 3 + length) then
            ! still arriving; a client that sends nothing gives up its place
            if (n < 0 .or. now - since > 2.0d0) then
                call api_answer(api_request_t(client=pending), 408, '{"error":"incomplete request"}')
                pending = -1
            end if
            return
        end if
        ready = .true.
        req%client = pending
        pending = -1
        text = got
        eol = index(text, achar(13) // achar(10))
        if (eol == 0) eol = len(text) + 1
        line = text(1:eol - 1)
        sp1 = index(line, " ")
        sp2 = index(line, " ", back=.true.)
        if (sp1 == 0 .or. sp2 <= sp1) sp2 = len(line) + 1
        req%method = line(1:max(0, sp1 - 1))
        req%path = line(sp1 + 1:sp2 - 1)
        req%query = ""
        q = index(req%path, "?")
        if (q > 0) then
            req%query = req%path(q + 1:)
            req%path = req%path(1:q - 1)
        end if
        head = index(text, achar(13) // achar(10) // achar(13) // achar(10))
        req%body = ""
        if (head > 0) req%body = text(head + 4:)
        req%authorised = len_trim(token) > 0 .and. index(text(1:max(1, head)), "Authorization: Bearer " // &
            trim(token) // achar(13)) > 0
    end function take

    subroutine api_answer(req, code, body)
        type(api_request_t), intent(in) :: req
        integer, intent(in) :: code
        character(*), intent(in) :: body
        character(len=:), allocatable :: text, reason
        character(len=16) :: num
        if (req%client < 0) return
        select case (code)
        case (200); reason = "OK"
        case (401); reason = "Unauthorized"
        case (404); reason = "Not Found"
        case (408); reason = "Request Timeout"
        case (409); reason = "Conflict"
        case default; reason = "Error"
        end select
        write (num, '(i0)') len(body)
        text = "HTTP/1.1 " // itoa(code) // " " // reason // achar(13) // achar(10) // &
            "Content-Type: application/json" // achar(13) // achar(10) // "Content-Length: " // trim(num) // &
            achar(13) // achar(10) // "Connection: close" // achar(13) // achar(10) // achar(13) // achar(10) // body
        call c_answer(int(req%client, c_int), text, int(len(text), c_long))
    end subroutine api_answer

    subroutine api_address(url, key, ok)
        !! The running window's API and token, from the `api` file.
        character(len=:), allocatable, intent(out) :: url, key
        logical, intent(out) :: ok
        call address_in(settings_dir() // "/api", url, key, ok)
    end subroutine api_address

    subroutine address_in(file, url, key, ok)
        !! A window's API and token, from an address file.
        character(*), intent(in) :: file
        character(len=:), allocatable, intent(out) :: url, key
        logical, intent(out) :: ok
        integer(kind=1), allocatable :: bytes(:)
        type(status_t) :: st
        character(len=:), allocatable :: text
        integer :: sp, port, ios
        url = ""
        key = ""
        ok = .false.
        call read_file(file, bytes, st)
        if (.not. st%ok()) return
        text = transfer(bytes, repeat(" ", size(bytes)))
        sp = index(text, " ")
        if (sp == 0) return
        read (text(1:sp - 1), *, iostat=ios) port
        if (ios /= 0) return
        url = "http://127.0.0.1:" // itoa(port)
        key = trim(adjustl(text(sp + 1:)))
        do while (len(key) > 0)
            if (iachar(key(len(key):len(key))) > 32) exit
            key = key(1:len(key) - 1)
        end do
        ok = len(key) > 0
    end subroutine address_in

    pure function itoa(v) result(s)
        integer, intent(in) :: v
        character(len=:), allocatable :: s
        character(len=16) :: t
        write (t, '(i0)') v
        s = trim(t)
    end function itoa

end module office_api
