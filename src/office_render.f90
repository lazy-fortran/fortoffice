module office_render
    !! Pages of a document as PNG files, drawn offscreen on the CPU exactly as
    !! the window draws them: `fortoffice docx render FILE DIR [DPI]` writes
    !! DIR/page-1.png, DIR/page-2.png, ... for comparison with other renderers.
    use iso_fortran_env, only: int8
    use fortstd, only: status_t, status_fail, STD_ERR_IO, STD_ERR_FORMAT
    use fortimg, only: image_t, png_encode
    use fortui, only: ui_init, ui_frame_begin, ui_present, ui_shutdown, ui_set_theme, &
        page_view_zoom, page_view_go
    use fortui_gui, only: gui_backend_t, gui_read_pixels
    use fortui_context, only: fortui_context_t, get_default_context
    use office_docx, only: docx_kind_t
    implicit none
    private

    public :: render_pages

contains

    subroutine render_pages(path, dir, dpi, n, st)
        character(*), intent(in) :: path, dir
        real, intent(in) :: dpi
        integer, intent(out) :: n
        type(status_t), intent(out) :: st
        type(docx_kind_t) :: doc
        type(gui_backend_t) :: b
        type(fortui_context_t), pointer :: ctx
        integer(int8), allocatable :: px(:, :, :)
        real :: zoom
        integer :: stat, w, h, k, frame, pw, ph
        n = 0
        call doc%open(path, st)
        ! the pages as printed: no marks of the editor
        doc%spelling = .false.
        if (.not. st%ok()) return
        zoom = dpi / 72.0
        pw = ceiling(maxval(doc%lay%pages(:)%w) * zoom)
        ph = ceiling(maxval(doc%lay%pages(:)%h) * zoom)
        b%offscreen = .true.
        b%cpu_only = .true.
        call ui_init(b, pw + 96, ph + 96, "fortoffice", stat=stat)
        if (stat /= 0) then
            st = status_fail(STD_ERR_IO, "cannot open an offscreen frame")
            return
        end if
        call ui_set_theme("classic")
        call page_view_zoom(doc%pv, zoom)
        do k = 1, size(doc%lay%pages)
            do frame = 1, 3
                call page_view_go(doc%pv, k)
                call ui_frame_begin()
                call doc%view("pages")
                call ui_present()
            end do
            ctx => get_default_context()
            call gui_read_pixels(ctx%backend, px, w, h)
            call write_page(px, w, h, nint(doc%lay%pages(k)%w * zoom), &
                nint(doc%lay%pages(k)%h * zoom), page_file(dir, k), st)
            if (.not. st%ok()) exit
            n = k
        end do
        call ui_shutdown()
    end subroutine render_pages

    function page_file(dir, k) result(s)
        character(*), intent(in) :: dir
        integer, intent(in) :: k
        character(len=:), allocatable :: s
        character(len=16) :: num
        write (num, '(i0)') k
        s = dir // "/page-" // trim(num) // ".png"
    end function page_file

    subroutine write_page(px, w, h, pw, ph, file, st)
        !! The page is the block of pure white whose top left corner is the
        !! first white pixel below and right of other pixels whose column is
        !! white for the page's height (the page before may show above it).
        integer(int8), intent(in) :: px(:, :, :)
        integer, intent(in) :: w, h, pw, ph
        character(*), intent(in) :: file
        type(status_t), intent(out) :: st
        type(image_t) :: img
        integer(int8), allocatable :: bytes(:)
        integer :: x0, y0, x, y, u, ios
        x0 = 0
        y0 = 0
        outer: do y = 2, h - 8
            do x = 2, w - 8
                if (white(x, y) .and. .not. white(x, y - 1) .and. .not. white(x - 1, y) .and. &
                    white(x + 8, y) .and. white(x, y + 8) .and. column_white(x, y)) then
                    x0 = x
                    y0 = y
                    exit outer
                end if
            end do
        end do outer
        ! a picture over the page's edge: the first row with a run of the
        ! page's width in colours other than the background's
        if (x0 == 0) call page_by_background()
        if (x0 == 0 .or. x0 + pw - 1 > w .or. y0 + ph - 1 > h) then
            st = status_fail(STD_ERR_FORMAT, "the page is not fully inside the offscreen frame")
            return
        end if
        img%width = pw
        img%height = ph
        img%channels = 3
        allocate (img%pixels(3, pw, ph))
        img%pixels = px(1:3, x0:x0 + pw - 1, y0:y0 + ph - 1)
        call png_encode(img, bytes, 6)
        open (newunit=u, file=file, access="stream", form="unformatted", status="replace", &
            action="write", iostat=ios)
        if (ios /= 0) then
            st = status_fail(STD_ERR_IO, "cannot write " // file)
            return
        end if
        write (u) bytes
        close (u)
    contains
        subroutine page_by_background()
            integer :: i, j, run, start
            do j = 1, h - ph + 1
                run = 0
                start = 0
                do i = 1, w
                    if (any(px(1:3, i, j) /= px(1:3, 12, h - 12))) then
                        if (run == 0) start = i
                        run = run + 1
                    else
                        if (abs(run - pw) <= 1) exit
                        run = 0
                    end if
                end do
                if (abs(run - pw) <= 1) then
                    x0 = start
                    y0 = j
                    return
                end if
            end do
        end subroutine page_by_background

        logical function column_white(i, j)
            !! The page's left edge: white for the page's full height.
            integer, intent(in) :: i, j
            integer :: jj
            column_white = j + ph - 1 <= h
            if (.not. column_white) return
            do jj = j, j + ph - 1
                if (.not. white(i, jj)) then
                    column_white = .false.
                    return
                end if
            end do
        end function column_white

        logical function white(i, j)
            integer, intent(in) :: i, j
            white = all(iand(int(px(1:3, i, j)), 255) == 255)
        end function white
    end subroutine write_page

end module office_render
