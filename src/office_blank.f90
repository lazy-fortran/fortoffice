module office_blank
    !! A new, empty Word document as Word 365 starts one: an A4 page with
    !! margins of 2.5 cm, Aptos 12 pt, lines of 1.15 and 8 pt after each
    !! paragraph, and headings 1 to 3.
    use iso_fortran_env, only: int8
    use fortstd, only: str_to_bytes
    use fortzip, only: zip_writer_t, zip_add, zip_finish
    use fortstd, only: status_t, read_file
    use fortooxml, only: docx_t, docx_open
    use fortodf, only: odt_t, odt_open
    implicit none
    private

    public :: blank_docx, open_docx_file, blank_odt, open_odt_file

    character(*), parameter :: W = 'xmlns:w="http://schemas.openxmlformats.org/wordprocessingml/2006/main"'
    character(*), parameter :: RT = 'http://schemas.openxmlformats.org/officeDocument/2006/relationships/'

contains

    subroutine open_docx_file(path, d, st)
        !! The Word document in file `path`; an empty file opens as a new
        !! document, as Word opens it.
        character(*), intent(in) :: path
        type(docx_t), intent(out) :: d
        type(status_t), intent(out) :: st
        integer(int8), allocatable :: bytes(:)
        call read_file(path, bytes, st)
        if (.not. st%ok()) return
        if (size(bytes) == 0) bytes = blank_docx()
        call docx_open(bytes, d, st)
    end subroutine open_docx_file

    subroutine open_odt_file(path, d, st)
        !! The OpenDocument text file in `path`; an empty file (such as a new
        !! document created by OpenCloud) opens as a blank A4 document.
        character(*), intent(in) :: path
        type(odt_t), intent(out) :: d
        type(status_t), intent(out) :: st
        integer(int8), allocatable :: bytes(:)
        call read_file(path, bytes, st)
        if (.not. st%ok()) return
        if (size(bytes) == 0) bytes = blank_odt()
        call odt_open(bytes, d, st)
    end subroutine open_odt_file

    function blank_odt() result(bytes)
        integer(int8), allocatable :: bytes(:)
        type(zip_writer_t) :: z
        character(*), parameter :: MIMETYPE = 'application/vnd.oasis.opendocument.text'
        call zip_add(z, "mimetype", str_to_bytes(MIMETYPE))
        call zip_add(z, "META-INF/manifest.xml", str_to_bytes( &
            '<?xml version="1.0" encoding="UTF-8"?>' // &
            '<manifest:manifest xmlns:manifest="urn:oasis:names:tc:opendocument:xmlns:manifest:1.0" ' // &
            'manifest:version="1.2">' // &
            '<manifest:file-entry manifest:full-path="/" manifest:version="1.2" manifest:media-type="' // MIMETYPE // '"/>' // &
            '<manifest:file-entry manifest:full-path="content.xml" manifest:media-type="text/xml"/>' // &
            '<manifest:file-entry manifest:full-path="styles.xml" manifest:media-type="text/xml"/>' // &
            '</manifest:manifest>'))
        call zip_add(z, "styles.xml", str_to_bytes( &
            '<?xml version="1.0" encoding="UTF-8"?>' // &
            '<office:document-styles ' // &
            'xmlns:office="urn:oasis:names:tc:opendocument:xmlns:office:1.0" ' // &
            'xmlns:style="urn:oasis:names:tc:opendocument:xmlns:style:1.0" ' // &
            'xmlns:fo="urn:oasis:names:tc:opendocument:xmlns:xsl-fo-compatible:1.0" ' // &
            'office:version="1.2">' // &
            '<office:automatic-styles>' // &
            '<style:page-layout style:name="pm1">' // &
            '<style:page-layout-properties fo:page-width="21cm" fo:page-height="29.7cm" ' // &
            'fo:margin-top="2.5cm" fo:margin-bottom="2cm" fo:margin-left="2.5cm" fo:margin-right="2.5cm"/>' // &
            '</style:page-layout>' // &
            '</office:automatic-styles>' // &
            '<office:master-styles>' // &
            '<style:master-page style:name="Standard" style:page-layout-name="pm1"/>' // &
            '</office:master-styles>' // &
            '</office:document-styles>'))
        call zip_add(z, "content.xml", str_to_bytes( &
            '<?xml version="1.0" encoding="UTF-8"?>' // &
            '<office:document-content ' // &
            'xmlns:office="urn:oasis:names:tc:opendocument:xmlns:office:1.0" ' // &
            'xmlns:text="urn:oasis:names:tc:opendocument:xmlns:text:1.0" ' // &
            'office:version="1.2">' // &
            '<office:body><office:text><text:p/></office:text></office:body>' // &
            '</office:document-content>'))
        call zip_finish(z, bytes)
    end function blank_odt

    function blank_docx() result(bytes)
        integer(int8), allocatable :: bytes(:)
        type(zip_writer_t) :: z
        call zip_add(z, "[Content_Types].xml", str_to_bytes('<?xml version="1.0" encoding="UTF-8" ' // &
            'standalone="yes"?><Types xmlns="http://schemas.openxmlformats.org/package/2006/content-types">' // &
            '<Default Extension="rels" ContentType="application/vnd.openxmlformats-package.relationships+xml"/>' // &
            '<Default Extension="xml" ContentType="application/xml"/><Override PartName="/word/document.xml" ' // &
            'ContentType="application/vnd.openxmlformats-officedocument.wordprocessingml.document.main+xml"/>' // &
            '<Override PartName="/word/styles.xml" ContentType="application/vnd.openxmlformats-officedocument.' // &
            'wordprocessingml.styles+xml"/><Override PartName="/word/settings.xml" ContentType="application/' // &
            'vnd.openxmlformats-officedocument.wordprocessingml.settings+xml"/></Types>'))
        call zip_add(z, "_rels/.rels", str_to_bytes('<?xml version="1.0" encoding="UTF-8" standalone="yes"?>' // &
            '<Relationships xmlns="http://schemas.openxmlformats.org/package/2006/relationships"><Relationship ' // &
            'Id="rId1" Type="' // RT // 'officeDocument" Target="word/document.xml"/></Relationships>'))
        call zip_add(z, "word/_rels/document.xml.rels", str_to_bytes('<?xml version="1.0" encoding="UTF-8" ' // &
            'standalone="yes"?><Relationships xmlns="http://schemas.openxmlformats.org/package/2006/' // &
            'relationships"><Relationship Id="rId1" Type="' // RT // 'styles" Target="styles.xml"/>' // &
            '<Relationship Id="rId2" Type="' // RT // 'settings" Target="settings.xml"/></Relationships>'))
        call zip_add(z, "word/settings.xml", str_to_bytes('<?xml version="1.0" encoding="UTF-8" ' // &
            'standalone="yes"?><w:settings ' // W // '><w:defaultTabStop w:val="708"/><w:compat>' // &
            '<w:compatSetting w:name="compatibilityMode" w:uri="http://schemas.microsoft.com/office/word" ' // &
            'w:val="15"/></w:compat></w:settings>'))
        call zip_add(z, "word/styles.xml", str_to_bytes('<?xml version="1.0" encoding="UTF-8" standalone="yes"?>' // &
            '<w:styles ' // W // '><w:docDefaults><w:rPrDefault><w:rPr><w:rFonts w:ascii="Aptos" ' // &
            'w:hAnsi="Aptos" w:eastAsia="Aptos" w:cs="Aptos"/><w:sz w:val="24"/><w:szCs w:val="24"/>' // &
            '<w:lang w:val="de-AT" w:eastAsia="en-US" w:bidi="ar-SA"/></w:rPr></w:rPrDefault><w:pPrDefault>' // &
            '<w:pPr><w:spacing w:after="160" w:line="278" w:lineRule="auto"/></w:pPr></w:pPrDefault>' // &
            '</w:docDefaults><w:style w:type="paragraph" w:default="1" w:styleId="Normal"><w:name ' // &
            'w:val="Normal"/><w:qFormat/></w:style>' // heading(1, 40, 360) // heading(2, 32, 160) // &
            heading(3, 28, 160) // '</w:styles>'))
        call zip_add(z, "word/document.xml", str_to_bytes('<?xml version="1.0" encoding="UTF-8" ' // &
            'standalone="yes"?><w:document ' // W // '><w:body><w:p/><w:sectPr><w:pgSz w:w="11906" ' // &
            'w:h="16838"/><w:pgMar w:top="1417" w:right="1417" w:bottom="1134" w:left="1417" ' // &
            'w:header="708" w:footer="708" w:gutter="0"/><w:cols w:space="708"/></w:sectPr></w:body>' // &
            '</w:document>'))
        call zip_finish(z, bytes)
    end function blank_docx

    function heading(level, size, before) result(s)
        !! Heading `level` in Aptos Display, `size` half points, `before` twips above.
        integer, intent(in) :: level, size, before
        character(len=:), allocatable :: s
        character(len=8) :: l, sz, b, o
        write (l, '(i0)') level
        write (sz, '(i0)') size
        write (b, '(i0)') before
        write (o, '(i0)') level - 1
        s = '<w:style w:type="paragraph" w:styleId="Heading' // trim(l) // '"><w:name w:val="heading ' // &
            trim(l) // '"/><w:basedOn w:val="Normal"/><w:next w:val="Normal"/><w:qFormat/><w:pPr>' // &
            '<w:keepNext/><w:keepLines/><w:spacing w:before="' // trim(b) // '" w:after="80"/>' // &
            '<w:outlineLvl w:val="' // trim(o) // '"/></w:pPr><w:rPr><w:rFonts w:ascii="Aptos Display" ' // &
            'w:hAnsi="Aptos Display"/><w:color w:val="0F4761"/><w:sz w:val="' // trim(sz) // '"/>' // &
            '<w:szCs w:val="' // trim(sz) // '"/></w:rPr></w:style>'
    end function heading

end module office_blank
