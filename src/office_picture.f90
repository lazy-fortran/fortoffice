module office_picture
    !! The pixels of a document's picture part: images and metafiles through
    !! fortimg, charts (DrawingML or OpenDocument) drawn from their chart part at the size they stand in.
    use iso_fortran_env, only: int8
    use fortstd, only: str_to_bytes
    use fortimg, only: image_t, image_decode, metafile_decode
    use fortooxml, only: document_t
    use office_metatext, only: metatext_install
    use office_chart, only: is_chart, chart_emf, model_emf
    use fortodf, only: odf_chart_read, is_odf_chart
    use fortdoc_chart, only: chart_t
    use fortstd, only: status_t
    use office_diagram, only: is_diagram, diagram_emf
    implicit none
    private

    public :: picture_decode

contains

    subroutine picture_decode(d, data, w, h, img, status)
        !! Part `data` of document d shown w by h points.
        class(document_t), intent(in) :: d
        character(*), intent(in) :: data
        real, intent(in) :: w, h
        type(image_t), intent(out) :: img
        integer, intent(out) :: status
        integer(int8), allocatable :: emf(:)
        type(chart_t) :: chart
        type(status_t) :: st
        call metatext_install()
        if (is_odf_chart(data)) then
            call odf_chart_read(data, chart, st)
            call model_emf(chart, max(w, 10.0), max(h, 10.0), emf)
            call metafile_decode(emf, img, status, max_side=max(64, nint(2.1 * max(w, h))))
        else if (is_chart(data)) then
            call chart_emf(data, d%theme_colors, max(w, 10.0), max(h, 10.0), emf)
            ! about 150 dots per inch
            call metafile_decode(emf, img, status, max_side=max(64, nint(2.1 * max(w, h))))
        else if (is_diagram(data)) then
            call diagram_emf(data, d%theme_colors, max(w, 10.0), max(h, 10.0), emf)
            call metafile_decode(emf, img, status, max_side=max(64, nint(2.1 * max(w, h))))
        else
            call image_decode(str_to_bytes(data), img, status, upright=.true.)
        end if
    end subroutine picture_decode

end module office_picture
