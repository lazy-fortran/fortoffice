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

    subroutine render_pages(path, dir, dpi, n, st, first, last)
        !! Pages first..last (all by default) of the file as DIR/page-K.png;
        !! n the last page written.
        character(*), intent(in) :: path, dir
        real, intent(in) :: dpi
        integer, intent(out) :: n
        integer, intent(in), optional :: first, last
        type(status_t), intent(out) :: st
        type(docx_kind_t) :: doc
        type(gui_backend_t) :: b
        type(fortui_context_t), pointer :: ctx
        integer(int8), allocatable :: px(:, :, :)
        real :: zoom
        integer :: stat, w, h, k, frame, pw, ph, inset, k0, k1
        n = 0
        call doc%open(path, st)
        ! the pages as printed: no marks of the editor, a workbook's printed
        ! pages rather than its grid
        doc%spelling = .false.
        doc%pages = .true.
        doc%printing = .true.
        if (.not. st%ok()) return
        ! an empty workbook prints nothing, as Excel says when asked to
        if (doc%book .and. doc%lay%n_items == 0) return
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
        ! pages as printed: no keyboard, so no caret
        doc%keys_taken = .true.
        k0 = 1
        k1 = size(doc%lay%pages)
        if (present(first)) k0 = max(1, first)
        if (present(last)) k1 = min(k1, last)
        do k = k0, k1
            do frame = 1, 3
                call page_view_go(doc%pv, k)
                call ui_frame_begin()
                call doc%view("pages")
                call ui_present()
            end do
            ctx => get_default_context()
            call gui_read_pixels(ctx%backend, px, w, h)
            ! the page view lies in the frame with an equal margin on every
            ! side; the page's place follows from the view's scroll (the last
            ! pages cannot scroll to the top), whatever the page shows
            pw = nint(doc%lay%pages(k)%w * zoom)
            inset = nint((w - doc%pv%width) / 2.0)
            call write_page(px, w, h, 1 + inset + nint(-doc%pv%scroll_x * doc%pv%zoom), &
                1 + inset + nint((doc%pv%top(k) - doc%pv%scroll) * doc%pv%zoom), pw, &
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

    subroutine write_page(px, w, h, x0, y0, pw, ph, file, st)
        !! The page of pw by ph pixels whose top left corner is (x0, y0) in
        !! the frame, as a PNG file.
        integer(int8), intent(in) :: px(:, :, :)
        integer, intent(in) :: w, h, x0, y0, pw, ph
        character(*), intent(in) :: file
        type(status_t), intent(out) :: st
        type(image_t) :: img
        integer(int8), allocatable :: bytes(:)
        integer :: u, ios
        if (x0 < 1 .or. y0 < 1 .or. x0 + pw - 1 > w .or. y0 + ph - 1 > h) then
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
    end subroutine write_page

end module office_render
