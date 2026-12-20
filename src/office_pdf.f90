module office_pdf
    !! A laid-out Word document as PDF through fortpdf: the layout's pages
    !! with their text, rectangles and pictures in the order the window draws
    !! them. Text goes in the font files the layout was measured with
    !! (substitutes included), each word spaced to its measured width, so
    !! line breaks and positions are the layout's. JPEG pictures pass through
    !! unless cropped; others are decoded and written as pixels.
    use iso_fortran_env, only: int8
    use fortstd, only: status_t, str_to_bytes
    use fortdoc, only: document_t
    use fortpdf, only: pdf_move_to, pdf_line_to, pdf_close_path, pdf_fill, pdf_stroke, pdf_opacity, pdf_turn
    use fortpdf, only: pdf_t, pdf_page, pdf_rect, pdf_text, pdf_font_file, pdf_image_rgba, &
        pdf_image_jpeg, pdf_draw_image, pdf_save, pdf_restore, pdf_clip_rect, pdf_write
    use fortimg, only: image_t, image_decode, image_convert
    use office_picture, only: picture_decode, picture_part, picture_effects
    use office_layout, only: picture_size
    use fortui, only: ui_font_file
    use office_layout, only: layout_t, ITEM_TEXT, ITEM_RECT, ITEM_IMAGE, ITEM_PATH
    implicit none
    private

    public :: export_pdf

contains

    subroutine export_pdf(d, L, path, st)
        !! The pages of layout L of document d written to `path`.
        class(document_t), intent(in) :: d
        type(layout_t), intent(in) :: L
        character(*), intent(in) :: path
        type(status_t), intent(out) :: st
        type(pdf_t) :: pdf
        character(len=128), allocatable :: keys(:)
        integer, allocatable :: font_ids(:), image_ids(:), first(:), next(:), last(:)
        integer :: p, i, n_keys, np
        np = size(L%pages)
        allocate (keys(64), font_ids(64), image_ids(max(1, L%n_images)))
        n_keys = 0
        image_ids = -1
        ! items of each page in their order (a linked list per page)
        allocate (first(np), last(np), next(L%n_items))
        first = 0
        last = 0
        next = 0
        do i = 1, L%n_items
            p = min(max(L%items(i)%page, 1), np)
            if (first(p) == 0) then
                first(p) = i
            else
                next(last(p)) = i
            end if
            last(p) = i
        end do
        do p = 1, np
            ! a hidden slide is not printed
            if (L%pages(p)%hidden) cycle
            call pdf_page(pdf, L%pages(p)%w, L%pages(p)%h)
            i = first(p)
            do while (i > 0)
                select case (L%items(i)%kind)
                case (ITEM_TEXT)
                    if (L%items(i)%opacity < 1.0 .or. L%items(i)%turn /= 0) then
                        call pdf_save(pdf)
                        if (L%items(i)%opacity < 1.0) call pdf_opacity(pdf, L%items(i)%opacity)
                        if (L%items(i)%turn /= 0) call pdf_turn(pdf, L%items(i)%x, L%items(i)%y, &
                            real(L%items(i)%turn))
                    end if
                    call text_item(i)
                    if (L%items(i)%opacity < 1.0 .or. L%items(i)%turn /= 0) call pdf_restore(pdf)
                case (ITEM_RECT)
                    if (L%items(i)%opacity < 1.0) then
                        call pdf_save(pdf)
                        call pdf_opacity(pdf, L%items(i)%opacity)
                    end if
                    call pdf_rect(pdf, L%items(i)%x, L%items(i)%y, L%items(i)%w, L%items(i)%h, L%items(i)%color)
                    if (L%items(i)%opacity < 1.0) call pdf_restore(pdf)
                case (ITEM_IMAGE)
                    call image_item(i)
                case (ITEM_PATH)
                    call path_item(i)
                end select
                i = next(i)
            end do
        end do
        call pdf_write(pdf, path, st)
    contains
        subroutine path_item(i)
            !! A path filled (its subpaths together), then stroked.
            integer, intent(in) :: i
            associate (it => L%items(i))
                if (.not. allocated(it%pts)) return
                if (it%color >= 0) then
                    if (it%opacity < 1.0) then
                        call pdf_save(pdf)
                        call pdf_opacity(pdf, it%opacity)
                    end if
                    call trace(i, .true.)
                    call pdf_fill(pdf, it%color)
                    if (it%opacity < 1.0) call pdf_restore(pdf)
                end if
                if (it%line >= 0) then
                    call trace(i, .false.)
                    call pdf_stroke(pdf, it%line, max(0.25, it%line_w))
                end if
            end associate
        end subroutine path_item

        subroutine trace(i, filling)
            !! Item i's subpaths as the PDF's path; filled ones all closed.
            integer, intent(in) :: i
            logical, intent(in) :: filling
            integer :: j, a, b, q
            associate (it => L%items(i))
                do j = 1, size(it%starts)
                    a = it%starts(j)
                    b = size(it%pts, 2)
                    if (j < size(it%starts)) b = it%starts(j + 1) - 1
                    call pdf_move_to(pdf, it%pts(1, a), it%pts(2, a))
                    do q = a + 1, b
                        call pdf_line_to(pdf, it%pts(1, q), it%pts(2, q))
                    end do
                    if (filling .or. it%shut(j)) call pdf_close_path(pdf)
                end do
            end associate
        end subroutine trace

        subroutine text_item(i)
            integer, intent(in) :: i
            integer :: font
            real :: thick
            associate (it => L%items(i))
                if (it%glyph > 0) then
                    font = font_of(trim(it%family), it%bold, it%italic)
                    call pdf_text(pdf, font, it%size, it%x, it%y, it%text, it%color, glyph=it%glyph)
                    return
                end if
                if (len(it%text) == 0) return
                font = font_of(trim(it%family), it%bold, it%italic)
                call pdf_text(pdf, font, it%size, it%x, it%y, it%text, it%color, width=it%w, scale=it%scale)
                ! as FortUI draws them on screen
                thick = max(0.4, it%size / 16.0)
                if (it%underline) call pdf_rect(pdf, it%x, it%y + 0.12 * it%size, it%w, thick, it%color)
                if (it%strike) call pdf_rect(pdf, it%x, it%y - 0.28 * it%size, it%w, thick, it%color)
            end associate
        end subroutine text_item

        integer function font_of(family, bold, italic) result(id)
            !! The PDF font of the file that measured family, bold and italic.
            character(*), intent(in) :: family
            logical, intent(in) :: bold, italic
            character(len=128) :: key
            character(len=:), allocatable :: file
            integer :: k, face
            character(len=128), allocatable :: more_keys(:)
            integer, allocatable :: more_ids(:)
            write (key, '(a, "|", l1, l1)') family, bold, italic
            do k = 1, n_keys
                if (keys(k) == key) then
                    id = font_ids(k)
                    return
                end if
            end do
            call ui_font_file(family, bold, italic, file, face)
            id = 0
            if (len(file) > 0) id = pdf_font_file(pdf, file, face)
            if (n_keys == size(keys)) then
                allocate (more_keys(2 * n_keys), more_ids(2 * n_keys))
                more_keys(1:n_keys) = keys
                more_ids(1:n_keys) = font_ids
                call move_alloc(more_keys, keys)
                call move_alloc(more_ids, font_ids)
            end if
            n_keys = n_keys + 1
            keys(n_keys) = key
            font_ids(n_keys) = id
        end function font_of

        subroutine image_item(i)
            !! A picture, cropped to its item by clipping the whole picture.
            integer, intent(in) :: i
            integer :: id
            real :: fw, fh
            associate (it => L%items(i))
                if (it%image < 1 .or. it%image > L%n_images) return
                id = image_id(it%image, any(it%crop > 0.0))
                if (id <= 0) then
                    call pdf_rect(pdf, it%x, it%y, it%w, it%h, int(z'DCDCDC'))
                    return
                end if
                ! a turned picture turned about its centre
                if (it%turn /= 0) then
                    call pdf_save(pdf)
                    call pdf_turn(pdf, it%x + 0.5 * it%w, it%y + 0.5 * it%h, real(it%turn))
                end if
                if (any(it%crop > 0.0)) then
                    fw = it%w / max(0.01, 1.0 - it%crop(1) - it%crop(3))
                    fh = it%h / max(0.01, 1.0 - it%crop(2) - it%crop(4))
                    call pdf_save(pdf)
                    call pdf_clip_rect(pdf, it%x, it%y, it%w, it%h)
                    call pdf_draw_image(pdf, id, it%x - it%crop(1) * fw, it%y - it%crop(2) * fh, fw, fh)
                    call pdf_restore(pdf)
                else
                    call pdf_draw_image(pdf, id, it%x, it%y, it%w, it%h)
                end if
                if (it%turn /= 0) call pdf_restore(pdf)
            end associate
        end subroutine image_item

        integer function image_id(k, cropped) result(id)
            !! The PDF image of picture k, made on first use (0 if unreadable).
            integer, intent(in) :: k
            logical, intent(in) :: cropped
            character(len=:), allocatable :: data
            integer(int8), allocatable :: bytes(:)
            type(image_t) :: img
            type(status_t) :: rst
            integer :: status
            real :: pw, ph
            id = image_ids(k)
            if (id >= 0) return
            id = 0
            call d%image(picture_part(L%images(k)), data, rst)
            if (rst%ok() .and. len(data) > 3) then
                bytes = str_to_bytes(data)
                ! JPEG files as they are, unless EXIF would turn them or
                ! effects change their pixels
                if (data(1:2) == achar(255) // achar(216) .and. .not. cropped .and. index(data(1:min(len(data), &
                    4096)), "Exif") == 0 .and. index(L%images(k), "#") == 0) id = pdf_image_jpeg(pdf, bytes)
                if (id == 0) then
                    call picture_size(L, k, pw, ph)
                    call picture_decode(d, data, pw, ph, img, status)
                    if (status == 0 .and. img%width > 0) then
                        call picture_effects(img, L%images(k))
                        call image_convert(img, 4)
                        id = pdf_image_rgba(pdf, img%pixels)
                    end if
                end if
            end if
            image_ids(k) = id
        end function image_id
    end subroutine export_pdf

end module office_pdf
