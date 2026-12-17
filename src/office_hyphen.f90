module office_hyphen
    !! Hyphenation points of words by Liang's patterns, read from the
    !! hyphenation dictionaries LibreOffice and the `hyphen` library install
    !! (hyph_de_AT.dic, hyph_en_US.dic, ...), else from the patterns compiled
    !! in with FORTOFFICE_HYPHEN. A language without either is not hyphenated.
    use iso_fortran_env, only: int8, int64
    use fortstd, only: str_map_t, read_file, status_t
    use office_hyphen_data, only: embedded_patterns
    implicit none
    private

    public :: hyphen_points

    type :: patterns_t
        character(len=16) :: lang = ""
        logical :: found = .false.
        type(str_map_t) :: map
        integer(int8), allocatable :: digits(:)
        integer :: n_digits = 0
        integer :: left_min = 2, right_min = 2
    end type patterns_t

    type(patterns_t), allocatable, save :: langs(:)
    integer, save :: n_langs = 0

    character(*), parameter :: DIRS(6) = [character(64) :: "/usr/share/hyphen", &
        "/usr/share/myspell/dicts", "/usr/local/share/hyphen", "/opt/homebrew/share/hyphen", &
        "/usr/share/hunspell", "/Applications/LibreOffice.app/Contents/Resources/extensions"]

contains

    subroutine hyphen_points(lang, word, points, n)
        !! Byte offsets in UTF-8 `word` after which it may break with a hyphen,
        !! in increasing order, for language `lang` ("de-AT", "en-US", ...).
        character(*), intent(in) :: lang, word
        integer, allocatable, intent(out) :: points(:)
        integer, intent(out) :: n
        integer :: k, nc, i, j, start, c, idx
        integer, allocatable :: cstart(:), value(:)
        character(len=:), allocatable :: low, key
        integer(int64) :: at
        allocate (points(len(word)))
        n = 0
        k = patterns_of(lang)
        if (k == 0) return
        if (.not. langs(k)%found) return
        ! characters of ".word." in lower case, with their byte starts in `low`
        low = "." // lower(word) // "."
        allocate (cstart(len(low) + 1))
        nc = 0
        i = 1
        do while (i <= len(low))
            nc = nc + 1
            cstart(nc) = i
            i = i + utf8_len(low(i:i))
        end do
        cstart(nc + 1) = len(low) + 1
        if (nc - 2 < langs(k)%left_min + langs(k)%right_min) return
        allocate (value(nc + 1))
        value = 0
        do start = 1, nc
            do j = start, min(nc, start + 15)
                key = low(cstart(start):cstart(j + 1) - 1)
                if (.not. langs(k)%map%get(key, at)) cycle
                do c = 0, j - start + 1
                    idx = start + c
                    value(idx) = max(value(idx), int(langs(k)%digits(at + c)))
                end do
            end do
        end do
        ! value(i) belongs to the gap before character i of ".word."; the gap
        ! after the word's character m is before character m + 2
        do i = langs(k)%left_min, nc - 2 - langs(k)%right_min
            if (mod(value(i + 2), 2) == 1) then
                n = n + 1
                points(n) = cstart(i + 2) - 2
            end if
        end do
    end subroutine hyphen_points

    function embedded_tag(tag) result(t)
        !! The compiled-in patterns for a language tag: English of Britain
        !! and its Commonwealth, else of the US; German for all its countries.
        character(*), intent(in) :: tag
        character(len=:), allocatable :: t
        t = tag(1:min(2, len(tag)))
        if (t == "en") then
            t = "en-US"
            if (len(tag) >= 5) then
                select case (tag(4:5))
                case ("GB", "IE", "AU", "NZ", "ZA", "IN")
                    t = "en-GB"
                end select
            end if
        end if
    end function embedded_tag

    integer function patterns_of(lang) result(k)
        !! The patterns of `lang`, read on first use (0 for none).
        character(*), intent(in) :: lang
        type(patterns_t), allocatable :: more(:)
        character(len=:), allocatable :: tag
        tag = lang
        if (len(tag) == 0) tag = "en-US"
        do k = 1, n_langs
            if (langs(k)%lang == tag) return
        end do
        if (.not. allocated(langs)) allocate (langs(4))
        if (n_langs == size(langs)) then
            allocate (more(2 * n_langs))
            more(1:n_langs) = langs
            call move_alloc(more, langs)
        end if
        n_langs = n_langs + 1
        k = n_langs
        langs(k)%lang = tag
        call load(langs(k), tag)
    end function patterns_of

    subroutine load(p, tag)
        !! The dictionary of the language tag (de-AT, then de-DE or another
        !! de_*), its patterns after NEXTLEVEL where it has two levels.
        type(patterns_t), intent(inout) :: p
        character(*), intent(in) :: tag
        integer(int8), allocatable :: bytes(:)
        type(status_t) :: st
        character(len=:), allocatable :: text, line, pat, letters
        character(len=5) :: loc
        integer :: d, pos, eol, i, nd, first_pattern
        logical :: latin1, there
        integer, allocatable :: dg(:)
        loc = tag(1:min(len(tag), 5))
        if (len(tag) >= 5) loc(3:3) = "_"
        if (len(tag) < 5) loc = tag(1:min(2, len(tag))) // "_" // upper2(tag(1:min(2, len(tag))))
        st%code = 1
        do d = 1, size(DIRS)
            inquire (file=trim(DIRS(d)) // "/hyph_" // trim(loc) // ".dic", exist=there)
            if (.not. there) cycle
            call read_file(trim(DIRS(d)) // "/hyph_" // trim(loc) // ".dic", bytes, st)
            if (st%ok()) exit
        end do
        if (.not. st%ok()) then
            ! the language's main country
            loc = tag(1:min(2, len(tag))) // "_" // upper2(tag(1:min(2, len(tag))))
            if (loc == "en_EN") loc = "en_US"
            if (loc == "da_DA") loc = "da_DK"
            do d = 1, size(DIRS)
                inquire (file=trim(DIRS(d)) // "/hyph_" // trim(loc) // ".dic", exist=there)
                if (.not. there) cycle
                call read_file(trim(DIRS(d)) // "/hyph_" // trim(loc) // ".dic", bytes, st)
                if (st%ok()) exit
            end do
        end if
        if (.not. st%ok()) then
            ! the patterns compiled into the program, as a dictionary
            call embedded_patterns(embedded_tag(tag), text, p%left_min, p%right_min)
            if (len(text) == 0) return
            text = "UTF-8" // achar(10) // text
        else
            allocate (character(len=size(bytes)) :: text)
            text = transfer(bytes, text)
        end if
        latin1 = index(text(1:min(len(text), 40)), "ISO8859-1") > 0
        first_pattern = 1
        i = index(text, achar(10) // "NEXTLEVEL")
        if (i > 0) first_pattern = i + 10
        allocate (p%digits(1024))
        pos = first_pattern
        if (first_pattern == 1) pos = index(text, achar(10)) + 1
        do while (pos <= len(text))
            eol = index(text(pos:), achar(10))
            if (eol == 0) then
                line = trim(text(pos:))
                pos = len(text) + 1
            else
                line = text(pos:pos + eol - 2)
                pos = pos + eol
            end if
            if (len(line) > 0) then
                if (line(len(line):len(line)) == achar(13)) line = line(1:len(line) - 1)
            end if
            if (len(line) == 0) cycle
            if (line(1:1) == "%" .or. line(1:1) == "#") cycle
            if (index(line, "LEFTHYPHENMIN") == 1) then
                read (line(14:), *, iostat=i) p%left_min
                cycle
            end if
            if (index(line, "RIGHTHYPHENMIN") == 1) then
                read (line(15:), *, iostat=i) p%right_min
                cycle
            end if
            if (index(line, " ") > 0 .or. index(line, "/") > 0) cycle
            if (latin1) then
                pat = from_latin1(line)
            else
                pat = line
            end if
            ! letters and the digit before each of them and after the last
            letters = ""
            allocate (dg(len(pat) + 1))
            dg = 0
            nd = 1
            i = 1
            do while (i <= len(pat))
                if (pat(i:i) >= "0" .and. pat(i:i) <= "9") then
                    dg(nd) = iachar(pat(i:i)) - 48
                    i = i + 1
                else
                    letters = letters // pat(i:i + utf8_len(pat(i:i)) - 1)
                    i = i + utf8_len(pat(i:i))
                    nd = nd + 1
                end if
            end do
            if (len(letters) > 0) then
                do while (p%n_digits + nd > size(p%digits))
                    call grow(p%digits)
                end do
                call p%map%set(lower(letters), int(p%n_digits + 1, int64))
                p%digits(p%n_digits + 1:p%n_digits + nd) = int(dg(1:nd), int8)
                p%n_digits = p%n_digits + nd
            end if
            deallocate (dg)
        end do
        p%found = p%n_digits > 0
        p%left_min = max(1, p%left_min)
        p%right_min = max(1, p%right_min)
    end subroutine load

    subroutine grow(a)
        integer(int8), allocatable, intent(inout) :: a(:)
        integer(int8), allocatable :: b(:)
        allocate (b(2 * size(a)))
        b(1:size(a)) = a
        call move_alloc(b, a)
    end subroutine grow

    function from_latin1(s) result(t)
        character(*), intent(in) :: s
        character(len=:), allocatable :: t
        integer :: i, c
        t = ""
        do i = 1, len(s)
            c = iachar(s(i:i))
            if (c < 128) then
                t = t // s(i:i)
            else
                t = t // achar(192 + c / 64) // achar(128 + mod(c, 64))
            end if
        end do
    end function from_latin1

    pure integer function utf8_len(c) result(n)
        character, intent(in) :: c
        integer :: b
        b = iachar(c)
        n = 1
        if (b >= 240) then
            n = 4
        else if (b >= 224) then
            n = 3
        else if (b >= 192) then
            n = 2
        end if
    end function utf8_len

    pure function lower(s) result(t)
        !! ASCII letters and Latin-1 capitals (UTF-8 C3 80 to C3 9E) in lower case.
        character(*), intent(in) :: s
        character(len=len(s)) :: t
        integer :: i, c
        t = s
        do i = 1, len(s)
            c = iachar(s(i:i))
            if (c >= 65 .and. c <= 90) t(i:i) = achar(c + 32)
            if (i > 1) then
                if (iachar(s(i - 1:i - 1)) == 195 .and. c >= 128 .and. c <= 158 .and. c /= 151) &
                    t(i:i) = achar(c + 32)
            end if
        end do
    end function lower

    pure function upper2(s) result(t)
        character(*), intent(in) :: s
        character(len=len(s)) :: t
        integer :: i, c
        t = s
        do i = 1, len(s)
            c = iachar(s(i:i))
            if (c >= 97 .and. c <= 122) t(i:i) = achar(c - 32)
        end do
    end function upper2

end module office_hyphen
