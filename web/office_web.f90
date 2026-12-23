program office_web
    !! fortoffice in a browser: the window's frame procedure on FortUI's web
    !! host. When opened standalone, loads the preloaded Welcome.docx. When
    !! opened by OpenCloud (WOPI), fetches the file from WOPISrc/contents using
    !! fortui_web_net, writes it into the Emscripten virtual filesystem, opens
    !! it, and POSTs saved bytes back whenever the file changes on disk.
    use, intrinsic :: iso_c_binding, only: c_int, c_char, c_int64_t
    use fortui, only: ui_init, ui_run, ui_frame_begin, ui_present
    use fortui_web, only: web_backend_t
    use fortui_web_net, only: web_transport_t
    use fortui_net_transport, only: NET_DONE, NET_FAILED
    use office_app, only: app_setup, app_open, app_frame
    implicit none

    integer, parameter :: REQ_GET = 1, REQ_PUT = 2
    integer, parameter :: ST_STANDALONE = 0, ST_LOADING = 1, ST_READY = 2, ST_ERROR = 3

    type(web_backend_t) :: backend
    type(web_transport_t) :: net
    integer :: stat, wopi_state, last_len
    logical :: uploading
    integer(c_int64_t) :: last_hash, pending_hash
    integer :: pending_len
    character(:), allocatable :: wopi_src, wopi_token, wopi_ext, doc_path, wopi_url, err_msg

    interface
        integer(c_int) function js_url_param(name, n, buf, cap) bind(C, name="fortui_web_url_param")
            import :: c_int, c_char
            character(kind=c_char), intent(in) :: name(*)
            integer(c_int), value :: n
            character(kind=c_char), intent(out) :: buf(*)
            integer(c_int), value :: cap
        end function js_url_param
    end interface

    wopi_state = ST_STANDALONE
    uploading = .false.
    last_hash = 0_c_int64_t
    last_len = -1
    pending_hash = 0_c_int64_t
    pending_len = -1
    err_msg = ""

    backend%root_id = "app"
    call ui_init(backend, 1000, 800, "fortoffice", stat=stat)
    if (stat /= 0) error stop "no browser document"
    call app_setup()

    wopi_src = get_param("WOPISrc")
    wopi_token = get_param("access_token")
    wopi_ext = sanitize_ext(get_param("ext"))

    if (len_trim(wopi_src) == 0) then
        doc_path = "/documents/Welcome.docx"
        call app_open(doc_path)
        wopi_state = ST_STANDALONE
    else
        doc_path = "/documents/wopi_doc." // wopi_ext
        wopi_url = trim(wopi_src) // "/contents?access_token=" // trim(wopi_token)
        if (net%start(REQ_GET, "GET", wopi_url, "", "", .false., "", .false.)) then
            wopi_state = ST_LOADING
        else
            wopi_state = ST_ERROR
            err_msg = "Could not start WOPI download"
        end if
    end if

    call ui_run(wopi_frame)

contains

    function get_param(name) result(val)
        character(*), intent(in) :: name
        character(:), allocatable :: val
        character(kind=c_char), allocatable :: buf(:)
        integer(c_int) :: n
        integer :: i
        allocate (buf(8192))
        n = js_url_param(name, int(len(name), c_int), buf, 8192_c_int)
        if (n <= 0) then
            val = ""
            return
        end if
        allocate (character(len=int(n)) :: val)
        do i = 1, int(n)
            val(i:i) = buf(i)
        end do
    end function get_param

    function sanitize_ext(raw) result(ext)
        character(*), intent(in) :: raw
        character(:), allocatable :: ext
        integer :: i, code
        character(len=16) :: buf
        integer :: n
        n = 0
        do i = 1, min(len_trim(raw), 16)
            code = iachar(raw(i:i))
            if ((code >= iachar('a') .and. code <= iachar('z')) .or. &
                (code >= iachar('0') .and. code <= iachar('9'))) then
                n = n + 1
                buf(n:n) = raw(i:i)
            else if (code >= iachar('A') .and. code <= iachar('Z')) then
                n = n + 1
                buf(n:n) = achar(code + 32)
            end if
        end do
        if (n == 0) then
            ext = "docx"
        else
            ext = buf(1:n)
        end if
    end function sanitize_ext

    integer(c_int64_t) function fnv1a_bytes(bytes) result(h)
        character(*), intent(in) :: bytes
        integer :: i
        integer(c_int64_t), parameter :: OFFSET = -3750763034362895579_c_int64_t
        integer(c_int64_t), parameter :: PRIME  = 1099511628211_c_int64_t
        h = OFFSET
        do i = 1, len(bytes)
            h = ieor(h, int(iachar(bytes(i:i)), c_int64_t))
            h = h * PRIME
        end do
    end function fnv1a_bytes

    subroutine write_bytes(path, bytes, ierr)
        character(*), intent(in) :: path, bytes
        integer, intent(out) :: ierr
        integer :: u
        open (newunit=u, file=path, access="stream", form="unformatted", &
            status="replace", action="write", iostat=ierr)
        if (ierr /= 0) return
        if (len(bytes) > 0) write (u, iostat=ierr) bytes
        close (u)
    end subroutine write_bytes

    subroutine read_bytes(path, bytes, ierr)
        character(*), intent(in) :: path
        character(:), allocatable, intent(out) :: bytes
        integer, intent(out) :: ierr
        integer :: u, sz
        logical :: ex
        inquire (file=path, exist=ex, size=sz)
        if (.not. ex .or. sz < 0) then
            bytes = ""
            ierr = 1
            return
        end if
        allocate (character(len=sz) :: bytes)
        if (sz == 0) then
            ierr = 0
            return
        end if
        open (newunit=u, file=path, access="stream", form="unformatted", &
            status="old", action="read", iostat=ierr)
        if (ierr /= 0) return
        read (u, iostat=ierr) bytes
        close (u)
    end subroutine read_bytes

    subroutine wopi_frame()
        integer :: st, code, ierr
        character(:), allocatable :: body, msg, disk_bytes
        integer(c_int64_t) :: h

        select case (wopi_state)
        case (ST_STANDALONE)
            call app_frame()

        case (ST_LOADING)
            call net%take(REQ_GET, st, code, body, msg)
            if (st == NET_DONE) then
                if (code == 200) then
                    call write_bytes(doc_path, body, ierr)
                    if (ierr == 0) then
                        last_len = len(body)
                        last_hash = fnv1a_bytes(body)
                        call app_open(doc_path)
                        wopi_state = ST_READY
                        call app_frame()
                        return
                    else
                        err_msg = "Failed to write document to browser storage"
                        print *, err_msg
                        wopi_state = ST_ERROR
                    end if
                else
                    err_msg = "WOPI download failed (HTTP " // trim(itoa(code)) // ")"
                    print *, err_msg
                    wopi_state = ST_ERROR
                end if
            else if (st == NET_FAILED) then
                err_msg = "WOPI download failed: " // msg
                print *, err_msg
                wopi_state = ST_ERROR
            end if
            call ui_frame_begin()
            call ui_present()

        case (ST_ERROR)
            call ui_frame_begin()
            call ui_present()

        case (ST_READY)
            if (uploading) then
                call net%take(REQ_PUT, st, code, body, msg)
                if (st == NET_DONE) then
                    uploading = .false.
                    if (code == 200) then
                        last_len = pending_len
                        last_hash = pending_hash
                    end if
                else if (st == NET_FAILED) then
                    uploading = .false.
                end if
            else
                call read_bytes(doc_path, disk_bytes, ierr)
                if (ierr == 0 .and. len(disk_bytes) > 0) then
                    h = fnv1a_bytes(disk_bytes)
                    if (len(disk_bytes) /= last_len .or. h /= last_hash) then
                        pending_len = len(disk_bytes)
                        pending_hash = h
                        uploading = net%start(REQ_PUT, "POST", wopi_url, disk_bytes, &
                            "application/octet-stream", .false., "", .false.)
                    end if
                end if
            end if
            call app_frame()
        end select
    end subroutine wopi_frame

    function itoa(v) result(s)
        integer, intent(in) :: v
        character(len=16) :: s
        write (s, '(i0)') v
    end function itoa

end program office_web
