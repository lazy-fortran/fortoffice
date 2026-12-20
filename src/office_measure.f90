module office_measure
    !! Measurement of text by FortUI's fonts (fortfont on the desktop).
    use fortui, only: ui_text_advance, ui_font_metrics, ui_font_east_asian
    use fortui_measure, only: ui_font_substitute, ui_font_file
    use fortui_fonts, only: font_lookup
    use fortfont, only: font_t, font_open_file, font_has
    use fortfont_find, only: font_find_office
    use office_layout, only: measurer_t
    implicit none
    private

    ! On a terminal every character takes one cell and every line one row:
    ! text is measured as CELL_W points a character and CELL_H a line, so the
    ! layout breaks lines where the terminal shows them.
    logical, save, public :: in_cells = .false.
    real, parameter, public :: CELL_W = 6.0, CELL_H = 12.0

    type, extends(measurer_t), public :: ui_measurer_t
    contains
        procedure :: advance => ui_advance
        procedure :: metrics => ui_metrics
        procedure :: has_family => ui_has_family
        procedure :: installed => ui_installed
        procedure :: covers => ui_covers
        procedure :: stretch => ui_stretch
    end type ui_measurer_t

    ! the fonts asked whether they have a character
    type :: cover_t
        character(len=64) :: family = ""
        logical :: ok = .false.
        type(font_t) :: font
    end type cover_t
    type(cover_t), save :: covering(16)
    integer, save :: n_covering = 0

    ! families asked before, and whether they are installed
    character(len=64), save :: known(256)
    logical, save :: present_(256)
    integer, save :: n_known = 0

    ! families drawn by a stand-in and the factor that gives it their width
    character(len=64), save :: stretched(128)
    logical, save :: stretched_bold(128)
    real, save :: stretch_of(128)
    integer, save :: n_stretched = 0

    ! the text whose width in ems WINDOWS_WIDTHS gives
    character(*), parameter :: SAMPLE = "The quick brown fox jumps over the lazy dog. " // &
        "PACK MY BOX WITH FIVE DOZEN LIQUOR JUGS 0123456789"

    ! families and their typographic descent in ems, for PowerPoint's lines
    character(len=64), save :: descended(64)
    real, save :: descent_em(64)
    integer, save :: n_descended = 0

contains

    real function ui_advance(self, family, bold, italic, size, text, kern) result(w)
        class(ui_measurer_t), intent(inout) :: self
        character(*), intent(in) :: family, text
        logical, intent(in) :: bold, italic
        real, intent(in) :: size
        logical, intent(in), optional :: kern
        integer :: k
        if (in_cells) then
            ! one cell for each character (not for UTF-8's continuation bytes)
            w = 0.0
            do k = 1, len(text)
                if (iand(iachar(text(k:k)), 192) /= 128) w = w + CELL_W
            end do
            return
        end if
        w = ui_text_advance(family, bold, italic, size, text, kern) * self%stretch(family, bold)
    end function ui_advance

    real function ui_stretch(self, family, bold) result(s)
        !! For a Windows family drawn by a stand-in, the factor that makes the
        !! stand-in as wide as the family, so lines break where they do in
        !! Office (Carlito for Calibri Light: 0.989); 1 otherwise.
        class(ui_measurer_t), intent(inout) :: self
        character(*), intent(in) :: family
        logical, intent(in) :: bold
        real :: own, its
        integer :: k
        s = 1.0
        if (in_cells) return
        do k = 1, n_stretched
            if (stretched(k) == family .and. (stretched_bold(k) .eqv. bold)) then
                s = stretch_of(k)
                return
            end if
        end do
        s = 1.0
        own = windows_width(family, bold)
        if (own > 0.0) then
            if (.not. self%installed(family)) then
                its = ui_text_advance(family, bold, .false., 1.0, SAMPLE)
                if (its > 0.0) s = max(0.7, min(1.3, own / its))
            end if
        end if
        if (n_stretched < size(stretched)) then
            n_stretched = n_stretched + 1
            stretched(n_stretched) = family
            stretched_bold(n_stretched) = bold
            stretch_of(n_stretched) = s
        end if
    end function ui_stretch

    real function windows_width(family, bold) result(width)
        !! The width in ems of SAMPLE in Windows 11's own cut of `family`
        !! (its bold where Windows has one), from WPF's advance widths; 0
        !! for a family Windows does not bring.
        character(*), intent(in) :: family
        logical, intent(in) :: bold
        real :: w(2)
        w = 0.0
        select case (family)
        case ("Aptos"); w = [45.169, 47.011]
        case ("Aptos Display"); w = [43.033, 44.920]
        case ("Aptos Light"); w = [44.245, 0.000]
        case ("Aptos Narrow"); w = [41.561, 42.533]
        case ("Aptos SemiBold"); w = [46.088, 0.000]
        case ("Arial"); w = [49.241, 51.121]
        case ("Arial Narrow"); w = [40.382, 0.000]
        case ("Bahnschrift"); w = [46.694, 0.000]
        case ("Book Antiqua"); w = [49.145, 50.777]
        case ("Bookman Old Style"); w = [53.518, 56.300]
        case ("Calibri"); w = [42.838, 43.704]
        case ("Calibri Light"); w = [42.369, 0.000]
        case ("Cambria"); w = [45.625, 48.394]
        case ("Candara"); w = [44.515, 44.817]
        case ("Century"); w = [51.730, 0.000]
        case ("Century Gothic"); w = [49.920, 49.997]
        case ("Consolas"); w = [52.231, 52.231]
        case ("Constantia"); w = [47.553, 50.088]
        case ("Corbel"); w = [44.266, 46.159]
        case ("Dubai"); w = [44.780, 46.190]
        case ("Ebrima"); w = [47.054, 50.251]
        case ("Franklin Gothic Medium"); w = [45.417, 0.000]
        case ("Gadugi"); w = [47.054, 50.251]
        case ("Garamond"); w = [45.666, 48.085]
        case ("Georgia"); w = [48.985, 55.758]
        case ("Impact"); w = [40.481, 0.000]
        case ("Ink Free"); w = [47.898, 0.000]
        case ("Javanese Text"); w = [48.903, 0.000]
        case ("Leelawadee UI"); w = [47.054, 50.218]
        case ("Lucida Sans Unicode"); w = [51.512, 0.000]
        case ("MS PGothic"); w = [45.656, 0.000]
        case ("MS Reference Sans Serif"); w = [54.256, 0.000]
        case ("Malgun Gothic"); w = [49.265, 51.782]
        case ("Microsoft JhengHei"); w = [49.816, 51.239]
        case ("Microsoft Sans Serif"); w = [49.051, 0.000]
        case ("Microsoft YaHei UI"); w = [51.209, 53.885]
        case ("Myanmar Text"); w = [47.054, 50.251]
        case ("Nirmala UI"); w = [47.054, 0.000]
        case ("Palatino Linotype"); w = [49.145, 50.738]
        case ("Segoe Print"); w = [56.611, 56.453]
        case ("Segoe Script"); w = [59.234, 59.234]
        case ("Segoe UI"); w = [47.054, 50.251]
        case ("Segoe UI Light"); w = [44.950, 0.000]
        case ("Segoe UI Semilight"); w = [45.923, 0.000]
        case ("Tahoma"); w = [47.704, 53.741]
        case ("Times New Roman"); w = [46.551, 48.892]
        case ("Trebuchet MS"); w = [46.858, 49.407]
        case ("Verdana"); w = [54.256, 60.011]
        case ("Yu Gothic"); w = [49.691, 52.012]
        end select
        width = w(1)
        if (bold .and. w(2) > 0.0) width = w(2)
    end function windows_width

    subroutine ui_metrics(self, family, bold, italic, size, ascent, descent, height)
        class(ui_measurer_t), intent(inout) :: self
        character(*), intent(in) :: family
        logical, intent(in) :: bold, italic
        real, intent(in) :: size
        real, intent(out) :: ascent, descent, height
        real :: win_ascent, win_descent, em
        if (in_cells) then
            ascent = 0.8 * CELL_H
            descent = CELL_H - ascent
            height = CELL_H
            return
        end if
        if (self%powerpoint) then
            ! PowerPoint's single line is 1.2 times the size, whatever the
            ! font, its baseline the font's typographic descent, at least
            ! 0.2295 of the size, above the line's foot (PowerPoint 2024's
            ! PDFs of text boxes in Calibri, Arial, Aptos, Cambria, Times New
            ! Roman, Segoe UI and Georgia at 12, 24 and 48 pt: within 0.009
            ! of the size); the layout scales it with proportional spacing
            descent = max(0.2295, typo_descent(family, bold, italic)) * size
            height = 1.2 * size
            ascent = height - descent
            return
        end if
        call ui_font_metrics(family, bold, italic, size, ascent, descent, height)
        ! a Windows font: Word's line and baseline, also where the font is
        ! missing and a stand-in is drawn (Caladea for Cambria: 1.15 against
        ! 1.172 of the size) or where the installed font's tables give another
        ! line (Cambria from Windows Server 2025: 1.176)
        if (windows_latin(family, win_ascent, em)) then
            ascent = win_ascent * size
            height = em * size
            descent = height - ascent
            return
        end if
        ! Word's lines of Chinese, Japanese and Korean fonts are 1.3 times
        ! their Windows ascent and descent, the extra half above, half below;
        ! for a missing Windows font its own metrics, not its stand-in's
        if (.not. (windows_east_asian(family, win_ascent, win_descent) .and. &
            .not. self%installed(family))) then
            if (.not. ui_font_east_asian(family, bold, italic, win_ascent, win_descent)) return
        end if
        em = win_ascent + win_descent
        if (em <= 0.0) return
        ascent = (win_ascent + 0.15 * em) * size
        descent = (win_descent + 0.15 * em) * size
        height = 1.3 * em * size
    end subroutine ui_metrics

    real function typo_descent(family, bold, italic) result(d)
        !! The OS/2 typographic descender, in ems, of the font that draws
        !! `family` (its hhea one without OS/2, 0.25 without a font).
        character(*), intent(in) :: family
        logical, intent(in) :: bold, italic
        character(len=:), allocatable :: path
        type(font_t) :: font
        integer :: k, idx
        do k = 1, n_descended
            if (descended(k) == family) then
                d = descent_em(k)
                return
            end if
        end do
        d = 0.25
        call ui_font_file(family, bold, italic, path, idx)
        if (len(path) > 0) then
            if (font_open_file(font, path, 16, idx)) then
                associate (t => font%sfnt)
                    if (t%units_per_em > 0) d = real(abs(merge(t%typo_descender, t%descender, &
                        t%typo_descender /= 0))) / real(t%units_per_em)
                end associate
            end if
        end if
        if (n_descended == size(descended)) return
        n_descended = n_descended + 1
        descended(n_descended) = family
        descent_em(n_descended) = d
    end function typo_descent

    logical function windows_latin(family, ascent, line) result(known)
        !! Baseline and line height, in ems, that Word 2024 gives Windows' and
        !! Office's common fonts: Windows ascent and the larger of the Windows
        !! and the typographic heights, or the typographic metrics where the
        !! font asks for them (OS/2 and hhea of the fonts in Windows 11).
        character(*), intent(in) :: family
        real, intent(out) :: ascent, line
        known = .true.
        select case (family)
        case ("Calibri", "Calibri Light", "Candara", "Constantia", "Corbel")
            ascent = 1950.0 / 2048.0
            line = 2500.0 / 2048.0
        case ("Cambria")
            ascent = 1946.0 / 2048.0
            line = 2401.0 / 2048.0
        case ("Segoe UI", "Segoe UI Light")
            ascent = 2210.0 / 2048.0
            line = 2724.0 / 2048.0
        case ("Consolas")
            ascent = 1884.0 / 2048.0
            line = 2398.0 / 2048.0
        case ("Book Antiqua")
            ascent = 1967.0 / 2048.0
            line = 2545.0 / 2048.0
        case ("Palatino Linotype")
            ascent = 2150.0 / 2048.0
            line = 2763.0 / 2048.0
        case ("Garamond")
            ascent = 1765.0 / 2048.0
            line = 2304.0 / 2048.0
        case ("Century")
            ascent = 2019.0 / 2048.0
            line = 2462.0 / 2048.0
        case ("Century Gothic")
            ascent = 1989.0 / 2048.0
            line = 2511.0 / 2048.0
        case ("Arial")
            ascent = 1854.0 / 2048.0
            line = 2355.0 / 2048.0
        case ("Arial Narrow")
            ascent = 1888.0 / 2048.0
            line = 2350.0 / 2048.0
        case ("Times New Roman")
            ascent = 1825.0 / 2048.0
            line = 2355.0 / 2048.0
        case ("Courier New")
            ascent = 1705.0 / 2048.0
            line = 2320.0 / 2048.0
        case ("Tahoma")
            ascent = 2049.0 / 2048.0
            line = 2472.0 / 2048.0
        case ("Verdana")
            ascent = 2059.0 / 2048.0
            line = 2489.0 / 2048.0
        case ("Georgia")
            ascent = 1878.0 / 2048.0
            line = 2327.0 / 2048.0
        case ("Trebuchet MS")
            ascent = 1923.0 / 2048.0
            line = 2378.0 / 2048.0
        case ("Franklin Gothic Medium")
            ascent = 1877.0 / 2048.0
            line = 2322.0 / 2048.0
        case ("Lucida Sans Unicode")
            ascent = 2246.0 / 2048.0
            line = 3147.0 / 2048.0
        case ("Lucida Console")
            ascent = 1616.0 / 2048.0
            line = 2048.0 / 2048.0
        case ("Bookman Old Style")
            ascent = 1831.0 / 2048.0
            line = 2404.0 / 2048.0
        case ("Comic Sans MS")
            ascent = 2257.0 / 2048.0
            line = 2854.0 / 2048.0
        case ("Impact")
            ascent = 2066.0 / 2048.0
            line = 2498.0 / 2048.0
        case ("Aptos", "Aptos Display", "Aptos Light", "Aptos Narrow")
            ascent = 1923.0 / 2048.0
            line = 2500.0 / 2048.0
        case ("Microsoft Sans Serif")
            ascent = 1888.0 / 2048.0
            line = 2318.0 / 2048.0
        case ("Sylfaen")
            ascent = 2062.0 / 2048.0
            line = 2697.0 / 2048.0
        case ("Bahnschrift")
            ascent = 1626.0 / 2048.0
            line = 2458.0 / 2048.0
        case ("Symbol")
            ascent = 2059.0 / 2048.0
            line = 2509.0 / 2048.0
        case ("Wingdings")
            ascent = 1841.0 / 2048.0
            line = 2273.0 / 2048.0
        case default
            known = .false.
            ascent = 0.0
            line = 0.0
        end select
    end function windows_latin

    logical function windows_east_asian(family, win_ascent, win_descent) result(known)
        !! The Windows ascent and descent, in ems, of Windows' Chinese,
        !! Japanese and Korean standard fonts (OS/2 usWinAscent, usWinDescent).
        character(*), intent(in) :: family
        real, intent(out) :: win_ascent, win_descent
        known = .true.
        select case (family)
        case ("SimSun", "NSimSun", "宋体", "新宋体", "SimHei", "黑体", "FangSong", "仿宋", "KaiTi", "楷体", &
                "仿宋_GB2312", "楷体_GB2312", "MS Gothic", "MS Mincho", "MS PGothic", "MS PMincho", &
                "ＭＳ ゴシック", "ＭＳ 明朝", "ＭＳ Ｐゴシック", "ＭＳ Ｐ明朝")
            win_ascent = 220.0 / 256.0
            win_descent = 36.0 / 256.0
        case ("Malgun Gothic", "맑은 고딕")
            win_ascent = 2229.0 / 2048.0
            win_descent = 495.0 / 2048.0
        case ("Yu Gothic", "游ゴシック")
            win_ascent = 2017.0 / 2048.0
            win_descent = 619.0 / 2048.0
        case ("Microsoft YaHei", "微软雅黑")
            win_ascent = 2167.0 / 2048.0
            win_descent = 536.0 / 2048.0
        case ("Microsoft JhengHei", "微軟正黑體")
            win_ascent = 2203.0 / 2048.0
            win_descent = 521.0 / 2048.0
        case default
            known = .false.
            win_ascent = 0.0
            win_descent = 0.0
        end select
    end function windows_east_asian

    logical function ui_has_family(self, family) result(yes)
        !! Installed, or replaced by a metric-compatible font.
        class(ui_measurer_t), intent(inout) :: self
        character(*), intent(in) :: family
        character(len=:), allocatable :: path
        integer :: k
        do k = 1, n_known
            if (known(k) == family) then
                yes = present_(k)
                return
            end if
        end do
        call font_lookup(family, "", 0, path)
        yes = len(path) > 0 .or. len(ui_font_substitute(family)) > 0
        if (n_known < size(known)) then
            n_known = n_known + 1
            known(n_known) = family
            present_(n_known) = yes
        end if
    end function ui_has_family

    logical function ui_installed(self, family) result(yes)
        !! The family itself is installed, not a substitute for it.
        class(ui_measurer_t), intent(inout) :: self
        character(*), intent(in) :: family
        character(len=:), allocatable :: path
        call font_lookup(family, "", 0, path)
        yes = len(path) > 0
    end function ui_installed

    logical function ui_covers(self, family, codepoint) result(yes)
        class(ui_measurer_t), intent(inout) :: self
        character(*), intent(in) :: family
        integer, intent(in) :: codepoint
        character(len=:), allocatable :: path, used
        integer :: k, idx
        yes = .true.
        if (in_cells) return
        do k = 1, n_covering
            if (covering(k)%family == family) then
                yes = covering(k)%ok
                if (yes) yes = font_has(covering(k)%font, codepoint)
                return
            end if
        end do
        yes = .false.
        if (n_covering == size(covering)) return
        n_covering = n_covering + 1
        covering(n_covering)%family = family
        call font_find_office(family, "", path, idx, used)
        if (len(path) > 0) covering(n_covering)%ok = font_open_file(covering(n_covering)%font, path, 16, idx)
        yes = covering(n_covering)%ok
        if (yes) yes = font_has(covering(n_covering)%font, codepoint)
    end function ui_covers

end module office_measure
