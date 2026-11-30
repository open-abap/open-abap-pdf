CLASS ltcl_pdf_test DEFINITION FOR TESTING RISK LEVEL HARMLESS DURATION SHORT.
  PRIVATE SECTION.
    METHODS test_create FOR TESTING RAISING cx_static_check.
    METHODS test_add_page FOR TESTING RAISING cx_static_check.
    METHODS test_render_empty FOR TESTING RAISING cx_static_check.
    METHODS test_text FOR TESTING RAISING cx_static_check.
    METHODS test_multiple_pages FOR TESTING RAISING cx_static_check.
    METHODS test_shapes FOR TESTING RAISING cx_static_check.
    METHODS test_mm_to_pt FOR TESTING RAISING cx_static_check.
    METHODS test_inch_to_pt FOR TESTING RAISING cx_static_check.
    METHODS test_fluent_api FOR TESTING RAISING cx_static_check.
    METHODS test_xref_byte_offsets FOR TESTING RAISING cx_static_check.
    METHODS test_fill_color FOR TESTING RAISING cx_static_check.
    METHODS test_winansi_text FOR TESTING RAISING cx_static_check.
    METHODS test_font_per_page FOR TESTING RAISING cx_static_check.
    METHODS test_default_font FOR TESTING RAISING cx_static_check.
    METHODS test_circle_curve FOR TESTING RAISING cx_static_check.

    METHODS byte_offset
      IMPORTING iv_pdf           TYPE xstring
                iv_pattern       TYPE string
      RETURNING VALUE(rv_offset) TYPE i.

    METHODS utf8
      IMPORTING iv_hex           TYPE xstring
      RETURNING VALUE(rv_string) TYPE string.

    METHODS page_stream
      IMPORTING iv_pdf           TYPE string
                iv_page          TYPE i
      RETURNING VALUE(rv_stream) TYPE string.
ENDCLASS.

CLASS ltcl_pdf_test IMPLEMENTATION.

  METHOD test_create.
    DATA(lo_pdf) = zcl_open_abap_pdf=>create( ).
    cl_abap_unit_assert=>assert_not_initial( lo_pdf ).
  ENDMETHOD.

  METHOD test_add_page.
    DATA(lo_pdf) = zcl_open_abap_pdf=>create( ).
    lo_pdf->add_page( ).

    cl_abap_unit_assert=>assert_equals(
      act = lo_pdf->get_page_count( )
      exp = 1 ).

    cl_abap_unit_assert=>assert_equals(
      act = lo_pdf->get_page_width( )
      exp = zcl_open_abap_pdf=>c_a4_width ).

    cl_abap_unit_assert=>assert_equals(
      act = lo_pdf->get_page_height( )
      exp = zcl_open_abap_pdf=>c_a4_height ).
  ENDMETHOD.

  METHOD test_render_empty.
    DATA(lo_pdf) = zcl_open_abap_pdf=>create( ).
    lo_pdf->add_page( ).
    DATA(lv_result) = lo_pdf->render( ).

    cl_abap_unit_assert=>assert_char_cp(
      act = lv_result
      exp = '*%PDF-1.4*' ).

    cl_abap_unit_assert=>assert_char_cp(
      act = lv_result
      exp = '*%%EOF*' ).
  ENDMETHOD.

  METHOD test_text.
    DATA(lo_pdf) = zcl_open_abap_pdf=>create( ).
    lo_pdf->add_page( ).
    lo_pdf->set_font( iv_name = 'Helvetica' iv_size = 16 ).
    lo_pdf->text( iv_x = 50 iv_y = 50 iv_text = 'Hello World' ).

    DATA(lv_result) = lo_pdf->render( ).

    cl_abap_unit_assert=>assert_char_cp(
      act = lv_result
      exp = '*(Hello World)*' ).
  ENDMETHOD.

  METHOD test_multiple_pages.
    DATA(lo_pdf) = zcl_open_abap_pdf=>create( ).
    lo_pdf->add_page( ).
    lo_pdf->add_page( ).
    lo_pdf->add_page( ).

    cl_abap_unit_assert=>assert_equals(
      act = lo_pdf->get_page_count( )
      exp = 3 ).

    DATA(lv_result) = lo_pdf->render( ).

    cl_abap_unit_assert=>assert_char_cp(
      act = lv_result
      exp = '*/Count 3*' ).
  ENDMETHOD.

  METHOD test_shapes.
    DATA(lo_pdf) = zcl_open_abap_pdf=>create( ).
    lo_pdf->add_page( ).
    lo_pdf->line( iv_x1 = 10 iv_y1 = 10 iv_x2 = 100 iv_y2 = 100 ).
    lo_pdf->rect( iv_x = 50 iv_y = 50 iv_width = 100 iv_height = 50 ).

    DATA(lv_result) = lo_pdf->render( ).

    " Just verify it renders without error
    cl_abap_unit_assert=>assert_char_cp(
      act = lv_result
      exp = '*%PDF-1.4*' ).
  ENDMETHOD.

  METHOD test_mm_to_pt.
    DATA(lv_pt) = zcl_open_abap_pdf=>mm_to_pt( 10 ).
    DATA(lv_pt_int) = CONV i( lv_pt ).
    " 10mm should be approximately 28.35 points
    cl_abap_unit_assert=>assert_number_between(
      lower = 28
      upper = 29
      number = lv_pt_int ).
  ENDMETHOD.

  METHOD test_inch_to_pt.
    DATA(lv_pt) = zcl_open_abap_pdf=>inch_to_pt( 1 ).
    " 1 inch = 72 points
    cl_abap_unit_assert=>assert_equals(
      act = lv_pt
      exp = 72 ).
  ENDMETHOD.

  METHOD test_fluent_api.
    " Test that fluent API works
    DATA(lv_result) = zcl_open_abap_pdf=>create(
      )->add_page(
      )->set_font( iv_name = 'Courier' iv_size = 12
      )->set_text_color( iv_r = 255 iv_g = 0 iv_b = 0
      )->text( iv_x = 100 iv_y = 100 iv_text = 'Red Text'
      )->render( ).

    cl_abap_unit_assert=>assert_char_cp(
      act = lv_result
      exp = '*(Red Text)*' ).
  ENDMETHOD.

  METHOD test_xref_byte_offsets.
    " every offset of the xref table and startxref point at the right byte
    " of the binary file, also with non-ASCII text in it
    DATA(lo_pdf) = zcl_open_abap_pdf=>create( ).
    lo_pdf->add_page( ).
    lo_pdf->text( iv_x = 50 iv_y = 50 iv_text = |Gr{ utf8( 'C3BCC39F' ) }e { utf8( 'E28093' ) } 10 { utf8( 'E282AC' ) }| ).
    DATA(lv_pdf) = lo_pdf->render( ).
    DATA(lv_bin) = lo_pdf->render_binary( ).

    FIND REGEX 'startxref\n(\d+)' IN lv_pdf SUBMATCHES DATA(lv_startxref).
    cl_abap_unit_assert=>assert_equals(
      act = byte_offset( iv_pdf = lv_bin iv_pattern = |xref\n0 | )
      exp = CONV i( lv_startxref ) ).

    DATA(lv_obj) = 1.
    FIND ALL OCCURRENCES OF REGEX '(\d{10}) 00000 n' IN lv_pdf RESULTS DATA(lt_results).
    cl_abap_unit_assert=>assert_not_initial( lt_results ).
    LOOP AT lt_results INTO DATA(ls_result).
      DATA(ls_sub) = ls_result-submatches[ 1 ].
      DATA(lv_offset) = CONV i( lv_pdf+ls_sub-offset(ls_sub-length) ).
      cl_abap_unit_assert=>assert_equals(
        act = byte_offset( iv_pdf = lv_bin iv_pattern = |\n{ lv_obj } 0 obj| ) + 1
        exp = lv_offset ).
      lv_obj = lv_obj + 1.
    ENDLOOP.
  ENDMETHOD.

  METHOD test_fill_color.
    " a filled rectangle uses the fill colour, the text after it the text colour
    DATA(lo_pdf) = zcl_open_abap_pdf=>create( ).
    lo_pdf->add_page( ).
    lo_pdf->set_text_color( iv_r = 255 iv_g = 0 iv_b = 0 ).
    lo_pdf->set_fill_color( iv_r = 0 iv_g = 0 iv_b = 255 ).
    lo_pdf->rect( iv_x = 10 iv_y = 10 iv_width = 20 iv_height = 20 iv_style = 'F' ).
    lo_pdf->text( iv_x = 10 iv_y = 50 iv_text = 'Red' ).

    DATA(lv_stream) = page_stream( iv_pdf = lo_pdf->render( ) iv_page = 1 ).
    cl_abap_unit_assert=>assert_char_cp(
      act = lv_stream
      exp = '*0 0 1 rg 10 811.89 20 20 re f*1 0 0 rg BT*(Red) Tj*' ).
  ENDMETHOD.

  METHOD test_winansi_text.
    DATA(lo_pdf) = zcl_open_abap_pdf=>create( ).
    lo_pdf->add_page( ).
    lo_pdf->text( iv_x = 50 iv_y = 50 iv_text = |Gr{ utf8( 'C3B6C39F' ) }e 5 { utf8( 'E282AC' ) } (a\\b)| ).
    DATA(lv_pdf) = lo_pdf->render( ).

    cl_abap_unit_assert=>assert_char_cp(
      act = lv_pdf
      exp = '*/Encoding /WinAnsiEncoding*' ).
    " o-umlaut = 246 = \366, sharp s = 223 = \337, euro = 128 = \200
    cl_abap_unit_assert=>assert_char_cp(
      act = lv_pdf
      exp = '*(Gr#\366#\337e 5 #\200 #\(a#\#\b#\)) Tj*' ).
    " the file holds nothing but ASCII apart from the binary marker
    cl_abap_unit_assert=>assert_equals(
      act = xstrlen( lo_pdf->render_binary( ) )
      exp = strlen( lv_pdf ) + 2 ).
  ENDMETHOD.

  METHOD test_font_per_page.
    " the font of a page is the one set when its text was written - not the
    " last font of the whole document - and carries over to the next page
    DATA(lo_pdf) = zcl_open_abap_pdf=>create( ).
    lo_pdf->add_page( ).
    lo_pdf->set_font( iv_name = 'Times-Roman' iv_size = 20 ).
    lo_pdf->text( iv_x = 10 iv_y = 10 iv_text = 'One' ).
    lo_pdf->add_page( ).
    lo_pdf->text( iv_x = 10 iv_y = 10 iv_text = 'Two' ).
    lo_pdf->set_font( iv_name = 'Courier' iv_size = 8 ).
    lo_pdf->text( iv_x = 10 iv_y = 30 iv_text = 'Three' ).
    DATA(lv_pdf) = lo_pdf->render( ).

    cl_abap_unit_assert=>assert_char_cp(
      act = page_stream( iv_pdf = lv_pdf iv_page = 1 )
      exp = '/F1 20 Tf BT*(One) Tj ET' ).
    cl_abap_unit_assert=>assert_char_cp(
      act = page_stream( iv_pdf = lv_pdf iv_page = 2 )
      exp = '/F1 20 Tf BT*(Two) Tj ET /F2 8 Tf BT*(Three) Tj ET' ).
  ENDMETHOD.

  METHOD test_default_font.
    " text without set_font( ) has a font: Helvetica 12
    DATA(lo_pdf) = zcl_open_abap_pdf=>create( ).
    lo_pdf->add_page( ).
    lo_pdf->text( iv_x = 10 iv_y = 10 iv_text = 'Hi' ).
    DATA(lv_pdf) = lo_pdf->render( ).

    cl_abap_unit_assert=>assert_char_cp(
      act = lv_pdf
      exp = '*/BaseFont /Helvetica*' ).
    cl_abap_unit_assert=>assert_char_cp(
      act = page_stream( iv_pdf = lv_pdf iv_page = 1 )
      exp = '/F1 12 Tf BT*' ).
  ENDMETHOD.

  METHOD test_circle_curve.
    " the control points sit 0.5523 * radius from the end points
    DATA(lo_pdf) = zcl_open_abap_pdf=>create( ).
    lo_pdf->add_page( iv_width = 400 iv_height = 400 ).
    lo_pdf->circle( iv_x = 200 iv_y = 200 iv_radius = 100 ).

    cl_abap_unit_assert=>assert_char_cp(
      act = page_stream( iv_pdf = lo_pdf->render( ) iv_page = 1 )
      exp = '300 200 m 300 255.23 255.23 300 200 300 c *' ).
  ENDMETHOD.

  METHOD byte_offset.
    DATA(lv_pattern) = cl_abap_codepage=>convert_to( iv_pattern ).
    FIND FIRST OCCURRENCE OF lv_pattern IN iv_pdf IN BYTE MODE MATCH OFFSET rv_offset.
    cl_abap_unit_assert=>assert_subrc( ).
  ENDMETHOD.

  METHOD utf8.
    " non-ASCII test text, the source itself stays 7 bit
    rv_string = cl_abap_codepage=>convert_from( iv_hex ).
  ENDMETHOD.

  METHOD page_stream.
    " the content streams are written in page order
    FIND ALL OCCURRENCES OF REGEX 'stream\n([^\n]*)\nendstream' IN iv_pdf RESULTS DATA(lt_results).
    DATA(ls_sub) = lt_results[ iv_page ]-submatches[ 1 ].
    rv_stream = iv_pdf+ls_sub-offset(ls_sub-length).
  ENDMETHOD.

ENDCLASS.
