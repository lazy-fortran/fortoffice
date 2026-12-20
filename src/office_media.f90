module office_media
    !! A slide's video or sound playing in a slide show. The file is
    !! written out of the deck once; its sound plays through the system's
    !! ffplay and its pictures come from the system's ffmpeg in stretches of
    !! a few seconds, the next one fetched while the current one shows, so
    !! the window never waits for a program.
    use iso_fortran_env, only: int8, int32
    use fortstd, only: status_t, write_file
    use fortav, only: av_info_t, av_probe, av_tool, av_frames_command, av_sound_command, av_frames
    use fortui_process, only: process_t, process_start, process_poll, process_cancel, PROCESS_DONE
    implicit none
    private

    ! seconds a stretch of pictures covers, and pictures a second
    real, parameter :: STRETCH = 3.0, FPS = 15.0

    type, public :: player_t
        !! What plays: the item it shows on, its file, its size in pixels,
        !! when it started, its length, the shown stretch of pictures (from
        !! `shown_at` seconds) and the next one being fetched or fetched.
        logical :: on = .false., video = .false.
        integer :: item = 0, width = 0, height = 0
        character(len=:), allocatable :: file
        double precision :: started = 0.0d0
        real :: seconds = 0.0, shown_at = 0.0, next_at = 0.0
        integer(int32), allocatable :: shown(:, :, :), next(:, :, :)
        logical :: next_ready = .false., fetching = .false.
        integer :: frame = 0, shown_frames = 0, next_frames = 0
        type(process_t) :: sound, pictures
    end type player_t

    public :: media_start, media_tick, media_stop, media_available

contains

    logical function media_available()
        !! Whether the system can play what fortav does not decode itself.
        media_available = len(av_tool("ffmpeg")) > 0
    end function media_available

    subroutine media_start(p, item, part, bytes, video, width, height, now)
        !! Play `bytes`, the deck's part `part`, on item `item`, its
        !! pictures width by height pixels, from now.
        type(player_t), intent(inout) :: p
        integer, intent(in) :: item, width, height
        character(*), intent(in) :: part, bytes
        logical, intent(in) :: video
        double precision, intent(in) :: now
        type(av_info_t) :: info
        type(status_t) :: st
        character(len=512) :: dir
        integer :: n, ios, dot
        call media_stop(p)
        call get_environment_variable("TMPDIR", dir, n, ios)
        if (ios /= 0 .or. n == 0) dir = "/tmp"
        dot = index(part, ".", back=.true.)
        p%file = trim(dir) // "/fortoffice-media-" // itoa(len(bytes)) // part(max(1, dot):)
        call write_file(p%file, transfer(bytes, [0_int8], len(bytes)), st)
        if (.not. st%ok()) return
        call av_probe(transfer(bytes, [0_int8], len(bytes)), info)
        p%seconds = real(info%seconds)
        if (p%seconds <= 0.0) p%seconds = huge(1.0)
        p%item = item
        p%video = video
        p%width = max(2, min(width, 1280))
        p%height = max(2, min(height, 720))
        p%started = now
        p%on = .true.
        p%frame = 0
        p%shown_frames = 0
        p%next_ready = .false.
        if (len(av_tool("ffplay")) > 0) call process_start(p%sound, av_sound_command(av_tool("ffplay"), p%file, 0.0))
        if (video .and. len(av_tool("ffmpeg")) > 0) call fetch(p, 0.0)
    end subroutine media_start

    subroutine media_tick(p, now, changed)
        !! Bring p to time `now`: `changed` when its shown picture changed.
        type(player_t), intent(inout) :: p
        double precision, intent(in) :: now
        logical, intent(out) :: changed
        real :: t
        integer :: k, n
        logical :: done
        changed = .false.
        if (.not. p%on) return
        done = process_poll(p%sound)
        t = real(now - p%started)
        if (t > p%seconds + 0.5) then
            p%on = .false.
            call process_cancel(p%pictures)
            return
        end if
        if (.not. p%video) return
        if (p%fetching) then
            if (process_poll(p%pictures)) then
                p%fetching = .false.
                if (p%pictures%status == PROCESS_DONE) then
                    call av_frames(p%pictures%output, p%width, p%height, p%next, n)
                    p%next_frames = n
                    p%next_ready = n > 0
                end if
            end if
        end if
        ! the next stretch takes over once its time has come (or nothing shows yet)
        if (p%next_ready .and. (p%shown_frames == 0 .or. t >= p%next_at)) then
            call move_alloc(p%next, p%shown)
            p%shown_frames = p%next_frames
            p%shown_at = p%next_at
            p%next_ready = .false.
            if (p%shown_at + STRETCH < p%seconds) call fetch(p, p%shown_at + STRETCH)
        end if
        if (p%shown_frames == 0) return
        k = max(1, min(p%shown_frames, 1 + int((t - p%shown_at) * FPS)))
        changed = k /= p%frame
        p%frame = k
    end subroutine media_tick

    subroutine media_stop(p)
        type(player_t), intent(inout) :: p
        call process_cancel(p%sound)
        call process_cancel(p%pictures)
        p%on = .false.
        p%fetching = .false.
        p%next_ready = .false.
        p%shown_frames = 0
        p%frame = 0
    end subroutine media_stop

    subroutine fetch(p, from)
        !! Ask ffmpeg for the stretch of pictures from `from` seconds.
        type(player_t), intent(inout) :: p
        real, intent(in) :: from
        call process_start(p%pictures, av_frames_command(av_tool("ffmpeg"), p%file, from, STRETCH, FPS, &
            p%width, p%height))
        p%next_at = from
        p%fetching = .true.
    end subroutine fetch

    function itoa(n) result(s)
        integer, intent(in) :: n
        character(len=:), allocatable :: s
        character(len=16) :: t
        write (t, '(i0)') n
        s = trim(t)
    end function itoa
end module office_media
