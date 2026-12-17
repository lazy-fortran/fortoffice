module office_metatext
    !! The glyphs of text in Windows metafiles (the pictures of equations of
    !! the Equation Editor and MathType, charts pasted from Excel), drawn with
    !! the installed fonts or their office substitutes; characters a font
    !! lacks come from DejaVu, which has the mathematical ones.
    use fortfont, only: font_t, glyph_t, font_open_file, font_set_size, font_glyph, font_has, &
        font_advance26
    use fortfont_find, only: font_find_office
    use fortimg, only: metafile_set_text
    implicit none
    private

    public :: metatext_install

    type :: face_t
        character(len=64) :: family = ""
        logical :: bold = .false., italic = .false., ok = .false.
        type(font_t) :: font
    end type face_t

    integer, parameter :: MAX_FACES = 24
    type(face_t), save, target :: faces(MAX_FACES)
    integer, save :: n_faces = 0
    character(len=16), parameter :: FALLBACKS(2) = [character(len=16) :: "DejaVu Serif", "DejaVu Sans"]

contains

    subroutine metatext_install()
        call metafile_set_text(draw)
    end subroutine metatext_install

    subroutine draw(face, height, weight, italic, text, cov, left, top, advance, ascent)
        character(*), intent(in) :: face, text
        real, intent(in) :: height
        integer, intent(in) :: weight
        logical, intent(in) :: italic
        real, allocatable, intent(out) :: cov(:, :)
        integer, intent(out) :: left, top
        real, intent(out) :: advance, ascent
        integer, parameter :: MAXC = 256
        type(glyph_t) :: g(MAXC)
        real :: pen(MAXC)
        integer :: cps(MAXC), n, i, pos, k, px, x0, x1, y0, y1, ix, iy, gx, gy, primary
        logical :: bold
        type(font_t), pointer :: f
        bold = weight >= 600
        primary = face_index(face, bold, italic)
        left = 0
        top = 0
        advance = 0.0
        ascent = 0.0
        allocate (cov(0, 0))
        if (primary == 0) return
        ! the em in pixels: a positive height is the cell of ascent and descent
        f => faces(primary)%font
        px = max(1, nint(abs(height)))
        call font_set_size(f, px)
        if (height > 0.0 .and. f%ascent - f%descent > 0) &
            px = max(1, nint(real(px) * real(px) / real(f%ascent - f%descent)))
        n = 0
        pos = 1
        do while (pos <= len(text) .and. n < MAXC)
            n = n + 1
            cps(n) = next_cp(text, pos)
        end do
        call font_set_size(f, px)
        ascent = real(f%ascent)
        x0 = huge(0)
        x1 = -huge(0)
        y0 = huge(0)
        y1 = -huge(0)
        advance = 0.0
        do i = 1, n
            k = covering(primary, cps(i), bold, italic, px)
            pen(i) = advance
            advance = advance + real(font_advance26(faces(k)%font, cps(i), .true.)) / 64.0
            if (.not. font_glyph(faces(k)%font, cps(i), g(i))) g(i)%width = 0
            if (g(i)%width <= 0 .or. g(i)%height <= 0 .or. .not. allocated(g(i)%alpha)) cycle
            x0 = min(x0, nint(pen(i)) + g(i)%left)
            x1 = max(x1, nint(pen(i)) + g(i)%left + g(i)%width)
            y0 = min(y0, -g(i)%top)
            y1 = max(y1, -g(i)%top + g(i)%height)
        end do
        if (x1 <= x0 .or. y1 <= y0) return
        deallocate (cov)
        allocate (cov(x1 - x0, y1 - y0))
        cov = 0.0
        do i = 1, n
            if (g(i)%width <= 0 .or. g(i)%height <= 0 .or. .not. allocated(g(i)%alpha)) cycle
            do gy = 1, g(i)%height
                iy = -g(i)%top + gy - y0
                do gx = 1, g(i)%width
                    ix = nint(pen(i)) + g(i)%left + gx - x0
                    cov(ix, iy) = min(1.0, cov(ix, iy) + real(iand(int(g(i)%alpha(gx, gy)), 255)) / 255.0)
                end do
            end do
        end do
        left = x0
        top = -y0
    end subroutine draw

    integer function covering(k, cp, bold, italic, px) result(c)
        !! Face k where it has `cp`, else the first fallback that has it.
        integer, intent(in) :: k, cp, px
        logical, intent(in) :: bold, italic
        integer :: j, alt
        c = k
        if (cp < 128 .or. font_has(faces(k)%font, cp)) return
        do j = 1, size(FALLBACKS)
            alt = face_index(trim(FALLBACKS(j)), bold, italic)
            if (alt == 0) cycle
            if (.not. font_has(faces(alt)%font, cp)) cycle
            call font_set_size(faces(alt)%font, px)
            c = alt
            return
        end do
    end function covering

    integer function face_index(family, bold, italic) result(k)
        character(*), intent(in) :: family
        logical, intent(in) :: bold, italic
        character(len=:), allocatable :: path, used, style
        integer :: idx, j
        do j = 1, n_faces
            if (faces(j)%family == family .and. (faces(j)%bold .eqv. bold) .and. &
                (faces(j)%italic .eqv. italic)) then
                k = merge(j, 0, faces(j)%ok)
                return
            end if
        end do
        k = 0
        if (n_faces == MAX_FACES) return
        n_faces = n_faces + 1
        faces(n_faces)%family = family
        faces(n_faces)%bold = bold
        faces(n_faces)%italic = italic
        style = trim(adjustl(trim(merge("Bold  ", "      ", bold)) // " " // merge("Italic", "      ", italic)))
        call font_find_office(family, style, path, idx, used)
        if (len(path) == 0 .and. len(style) > 0) call font_find_office(family, "", path, idx, used)
        if (len(path) == 0) return
        faces(n_faces)%ok = font_open_file(faces(n_faces)%font, path, 32, idx)
        if (faces(n_faces)%ok) k = n_faces
    end function face_index

    integer function next_cp(s, i) result(c)
        character(*), intent(in) :: s
        integer, intent(inout) :: i
        integer :: b0, n, j
        b0 = iachar(s(i:i))
        if (b0 < 128) then
            n = 0
            c = b0
        else if (b0 >= 240) then
            n = 3
            c = iand(b0, 7)
        else if (b0 >= 224) then
            n = 2
            c = iand(b0, 15)
        else
            n = 1
            c = iand(b0, 31)
        end if
        do j = 1, n
            if (i + j > len(s)) exit
            c = c * 64 + iand(iachar(s(i + j:i + j)), 63)
        end do
        i = i + n + 1
    end function next_cp

end module office_metatext
