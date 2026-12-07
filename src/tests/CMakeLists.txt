#########
# Tests #
#########

# Link all the executables to cgns and hdf5
if(CGNS_BUILD_SHARED)
  set(TESTS_LK_LIBS cgns_shared)
else()
  set(TESTS_LK_LIBS cgns_static)
endif()

if (CGNS_ENABLE_HDF5 AND HDF5_LIBRARY)
  list(APPEND TESTS_LK_LIBS ${HDF5_LIBRARY})
  if(HDF5_NEED_ZLIB AND ZLIB_LIBRARY)
    list(APPEND TESTS_LK_LIBS ${ZLIB_LIBRARY})
  endif()
  if(HDF5_NEED_SZIP AND SZIP_LIBRARY)
    list(APPEND TESTS_LK_LIBS ${SZIP_LIBRARY})
  endif()
  if(HDF5_NEED_MPI AND MPI_LIBS)
    list(APPEND TESTS_LK_LIBS ${MPI_LIBS})
  endif()
endif ()

if (NOT WIN32)
  list(APPEND TESTS_LK_LIBS m)
endif ()

# Set the files needed by each test
set(cgioc_FILES cgioc.c)
set(dbtest_FILES dbtest.c utils.c)
set(elemtest_FILES elemtest.c)
set(open_cgns_FILES open_cgns.c utils.c)
set(ser_benchmark_hdf5_FILES ser_benchmark_hdf5.c)
set(test_core_vfd_FILES test_core_vfd.c)
set(test_exts_FILES test_exts.c)
set(test_goto_FILES test_goto.c)
set(test_partial_FILES test_partial.c)
set(test_ver31_FILES test_ver31.c)
set(test_multifam_FILES test_multifam.c)
set(test_general_rind_FILES test_general_rind.c)
set(test_general_reshape_FILES test_general_reshape.c)
set(test_bbox_FILES test_bbox.c)
set(write_array_FILES write_array.c utils.c)
set(write_bcdata_FILES write_bcdata.c utils.c)
set(write_links_FILES write_links.c utils.c)
set(write_rind_FILES write_rind.c)
set(write_test_FILES write_test.c)
set(write_zones_FILES write_zones.c utils.c)
set(HO_TESTS
    test_high_order test_hexa_order2 test_3d_elements
    test_high_order_quad test_high_order_hexa test_modal_interpolation
    test_spacetime test_serendipity test_isoparametric test_mixed_ho
    test_high_order_bar
)
set(test_family_tree_FILES test_family_tree.c)
set(test_complex_FILES test_complex.c)
set(test_convert_elem_FILES test_convert_elem.c)
set(test_back_comp_FILES test_back_comp.c)
set(test_particle_FILES test_particle.c)
set(test_error_handling_FILES test_error_handling.c)
set(test_variable_order_FILES test_variable_order.c)
set(test_characteristic_length_FILES test_characteristic_length.c)
set(test_structured_ptset_solution_FILES test_structured_ptset_solution.c)
set(test_degree_zero_FILES test_degree_zero.c)
set(test_cgnscheck_ho_resolve_FILES test_cgnscheck_ho_resolve.c)
set(test_cpex45_review_FILES test_cpex45_review.c)
set(test_ho_compliance_FILES test_ho_compliance.c)
set(test_distribution_FILES test_distribution.c)
set(test_distribution_nodes_FILES test_distribution_nodes.c)
set(test_worked_example_FILES test_worked_example.c)
set(test_element_traits_FILES test_element_traits.c)
set(test_unicode_FILES test_unicode.c)
#set(cgiof_FILES cgiof.F90)
#set(cgwrite_FILES cgwrite.F90)
#set(cgread_FILES cgread.F90)
#set(cgzconn_FILES cgzconn.F90)
#set(cgsubreg_FILES cgsubreg.F90)
set(cgiof_f03_FILES cgiof_f03.F90)
set(cgwrite_f03_FILES cgwrite_f03.F90)
set(cgread_f03_FILES cgread_f03.F90)
set(cgzconn_f03_FILES cgzconn_f03.F90)
set(cgsubreg_f03_FILES cgsubreg_f03.F90)
set(test_general_rindf_FILES test_general_rindf.F90)
set(test_family_treef_FILES test_family_treef.F90)
set(test_bboxf_FILES test_bboxf.F90)
set(test_complexf_FILES test_complexf.F90)
set(test_particlef_FILES test_particlef.F90 utilsf.F90)
set(test_high_orderf_FILES test_high_orderf.F90)
set(test_cg_npe_f_FILES test_cg_npe_f.F90)
set(test_ho_apif_FILES test_ho_apif.F90)

# HDF5-specific tests
set(cgioc_hdf_FILES cgioc_hdf.c)

# 64-bit tests
set(test64c_FILES test64c.c utils.c)
# Note: test64f.F90 and test64f_f03.F90 use fixed-form syntax despite .F90 extension
# In autotools, these are in a separate FALL64 variable and may not be regularly built
set(test64f_FILES test64f.F90)
set(test64f_f03_FILES test64f_f03.F90)

# Build all C tests whose sources are listed in ${name}_FILES variables above.
set(C_TESTS_LIST
    cgioc dbtest elemtest open_cgns ser_benchmark_hdf5
    test_core_vfd test_exts test_goto test_partial test_ver31
    test_multifam test_general_rind test_general_reshape
    write_array write_bcdata write_links write_rind write_test write_zones
    test_family_tree test_bbox test_complex test_convert_elem
    test_back_comp test_particle test_error_handling test_variable_order
    test_characteristic_length test_degree_zero test_distribution
    test_element_traits test_structured_ptset_solution
    test_cgnscheck_ho_resolve test_cpex45_review test_ho_compliance
    test_distribution_nodes test_worked_example
)
foreach(t IN LISTS C_TESTS_LIST)
    add_executable(${t} ${${t}_FILES})
endforeach()

# High-order tests share utils.c and do not use the _FILES variable pattern.
foreach(HO_TEST IN LISTS HO_TESTS)
    add_executable(${HO_TEST} ${HO_TEST}.c utils.c)
endforeach()
list(APPEND C_TESTS_LIST ${HO_TESTS})

# Conditionally add HDF5-specific tests
if (CGNS_ENABLE_HDF5)
  add_executable( cgioc_hdf ${cgioc_hdf_FILES} )
  list(APPEND C_TESTS_LIST cgioc_hdf)
  # Unicode filepath test requires HDF5 >= 2.0.0
  if (HDF5_VERSION VERSION_GREATER_EQUAL "2.0.0")
    add_executable( test_unicode ${test_unicode_FILES} )
    list(APPEND C_TESTS_LIST test_unicode)
  endif()
endif()

# Conditionally add 64-bit tests
if (CGNS_ENABLE_64BIT)
  add_executable( test64c ${test64c_FILES} )
  list(APPEND C_TESTS_LIST test64c)
endif()

set(SKIP_TESTS
        dbtest)
# Modern Linking
foreach(TGTNAME ${C_TESTS_LIST})
  target_link_libraries(${TGTNAME} PRIVATE ${TESTS_LK_LIBS})
endforeach()

# Conditionally build the fortran tests
if (CGNS_ENABLE_FORTRAN)
	#add_executable( f2c_test           ${f2c_test_FILES}           )
	add_executable( cgiof_f03          ${cgiof_f03_FILES}          )
	add_executable( cgwrite_f03        ${cgwrite_f03_FILES}        )
	add_executable( cgread_f03         ${cgread_f03_FILES}         )
	add_executable( cgzconn_f03        ${cgzconn_f03_FILES}        )
	add_executable( cgsubreg_f03       ${cgsubreg_f03_FILES}       )
	add_executable( test_general_rindf ${test_general_rindf_FILES} )
	add_executable( test_family_treef  ${test_family_treef_FILES}  )
	add_executable( test_bboxf         ${test_bboxf_FILES}         )
        add_executable( test_complexf      ${test_complexf_FILES}      )
        add_executable( test_particlef     ${test_particlef_FILES}     )
        add_executable( test_high_orderf   ${test_high_orderf_FILES}   )
        add_executable( test_cg_npe_f      ${test_cg_npe_f_FILES}      )
        add_executable( test_ho_apif       ${test_ho_apif_FILES}       )

	# 64-bit Fortran tests (conditional on 64-bit support)
	# Both test64f.F90 and test64f_f03.F90 use fixed-form syntax despite .F90 extension
	if (CGNS_ENABLE_64BIT)
	  add_executable( test64f ${test64f_FILES} )
	  set_source_files_properties(${test64f_FILES} PROPERTIES Fortran_FORMAT FIXED)

	  add_executable( test64f_f03 ${test64f_f03_FILES} )
	  set_source_files_properties(${test64f_f03_FILES} PROPERTIES Fortran_FORMAT FIXED)
	endif()
#	if (NOT CGNS_ENABLE_64BIT)
# Don't build the F77 source because they will fail if ENABLE_64BIT is used
#	  add_executable( cgiof       ${cgiof_FILES}  )
#	  add_executable( cgwrite      ${cgwrite_FILES}  )
#	  add_executable( cgread       ${cgread_FILES}   )
#	  add_executable( cgzconn      ${cgzconn_FILES}  )
#	  add_executable( cgsubreg     ${cgsubreg_FILES}  )
#	endif (NOT CGNS_ENABLE_64BIT)
	set(FORTRAN_TESTS_LIST
	cgiof_f03          
	cgwrite_f03        
	cgread_f03         
	cgzconn_f03        
	cgsubreg_f03       
	test_general_rindf 
	test_family_treef  
	test_bboxf
        test_complexf
        test_particlef
        test_high_orderf
        test_cg_npe_f
        test_ho_apif
        )

	# Conditionally add 64-bit Fortran tests
	if (CGNS_ENABLE_64BIT)
	  list(APPEND FORTRAN_TESTS_LIST test64f test64f_f03)
	endif()

	# Modern Linking
	foreach(TGTNAME ${FORTRAN_TESTS_LIST})
	  target_link_libraries(${TGTNAME} PRIVATE ${TESTS_LK_LIBS})
	endforeach()
endif ()

# Add the tests so that ctest can find them
if (CGNS_ENABLE_TESTS)

  file(COPY data DESTINATION ${CMAKE_CURRENT_BINARY_DIR})

  foreach(TARGETNAME ${C_TESTS_LIST})
    if ( ${TARGETNAME} IN_LIST SKIP_TESTS )
      continue()
    endif()
    if (${TARGETNAME} STREQUAL "test64c")
      # Use 2.2 GB to exercise the >2 GB single-array write/read path without
      # requiring excessive disk space on CI runners. -e 0 skips the element
      # connectivity array (which would double file size), -t enables timing output.
      add_test(NAME ${TARGETNAME} COMMAND ${TARGETNAME} -m 2.2g -e 0 -t)
    else()
      add_test(NAME ${TARGETNAME} COMMAND ${TARGETNAME})
    endif()
    set_property (TEST ${TARGETNAME} PROPERTY SKIP_RETURN_CODE 125)
    # On windows help ctest to find the required dlls
    if(CGNS_BUILD_SHARED)
      set_tests_properties(${TARGETNAME} PROPERTIES ENVIRONMENT_MODIFICATION
        "PATH=path_list_prepend:$<$<BOOL:${WIN32}>:$<JOIN:$<TARGET_RUNTIME_DLL_DIRS:${TARGETNAME}>,\;>>")
    endif()

  endforeach()

  # ------------------------------------------------------------------------
  # Validate the high-order files with cgnscheck, in default and strict mode.
  #
  # This is the test suite's only automated coverage of CPEX-0045 validation
  # defects and of "cgnscheck -s" strict mode.  cgnscheck always exits 0, so
  # failure is detected from its output instead of its return code.
  #
  # Only files that carry a complete grid (coordinates + Elements_t) are listed
  # here; several high-order tests write family-level interpolation nodes only,
  # and cgnscheck rightly reports those as structurally incomplete.
  # ------------------------------------------------------------------------
  set(CGNSCHECK_HO_FILES
      high_order.cgns                  # test_high_order
      test_mixed_ho_simple.cgns        # test_mixed_ho (MIXED: 2 TRI_3 + 1 QUAD_4)
      test_degree_zero_modal.cgns      # test_degree_zero: (p,q)=(0,0) modal
      test_degree_zero_lagrange.cgns   # test_degree_zero: (p,q)=(0,0) Lagrange
      test_degree_zero_spacetime.cgns  # test_degree_zero: (p,q)=(0,2)
      test_dist_match.cgns             # test_distribution: coords match the name
      test_dist_reordered.cgns         # test_distribution: same set, reordered
      test_dist_equi.cgns              # test_distribution: equidistant, named so
      test_dist_wb_p3.cgns             # test_distribution: WarpAndBlend p=3
      test_dist_wb_p3_reord.cgns       # test_distribution: same W&B set, reordered
      test_dist_wb_p4.cgns             # test_distribution: WarpAndBlend p=4
      test_dist_wbtet_p2.cgns          # test_distribution: TETRA W&B p=2
      test_dist_wbtet_p3.cgns          # test_distribution: TETRA W&B p=3
      test_charlen_bndsec.cgns         # test_characteristic_length: cells + a
                                       #   separate QUAD_4 boundary section
      test_charlen_mixedsec.cgns       # test_characteristic_length: one MIXED
                                       #   section of cells and faces
      test_structured_ptset_solution.cgns # test_structured_ptset_solution: plain
                                       #   3-D Structured zone, CellCenter+PointRange --
                                       #   the fixture check_solution()'s point-set
                                       #   buffer-overflow fix (688b3530) needs and
                                       #   the HO suite otherwise never provides,
                                       #   since it is Unstructured-only
      ho_compliance_modal.cgns        # test_ho_compliance
      ho_compliance_quad9.cgns        # test_ho_compliance
      ho_compliance_stability.cgns    # test_ho_compliance
      ho_compliance_time.cgns         # test_ho_compliance
      ho_compliance_origin.cgns       # test_ho_compliance
  )
  # A fixture, not DEPENDS: ctest honours FIXTURES_REQUIRED even when the run is
  # filtered with -R, so the producers cannot be skipped, leaving a cgnscheck
  # test to run against a file that was never written.
  set_tests_properties(test_high_order test_mixed_ho test_degree_zero
                       test_distribution test_characteristic_length
                       test_structured_ptset_solution test_serendipity
                       test_variable_order test_ho_compliance
                       PROPERTIES FIXTURES_SETUP HO_TEST_FILES)

  foreach(HOFILE IN LISTS CGNSCHECK_HO_FILES)
    foreach(MODE default strict)
      if (MODE STREQUAL "strict")
        set(_args -s)
        set(_suffix strict)
      else()
        set(_args)
        set(_suffix default)
      endif()
      add_test(NAME cgnscheck_${HOFILE}_${_suffix}
               COMMAND cgnscheck ${_args} ${HOFILE})
      # cgnscheck exits 1 when it finds errors, which ctest treats as a
      # failure; the regex is a second guard in case a diagnostic is ever
      # printed without being counted.  Warnings are tolerated.
      set_tests_properties(cgnscheck_${HOFILE}_${_suffix} PROPERTIES
        FAIL_REGULAR_EXPRESSION "ERROR"
        FIXTURES_REQUIRED HO_TEST_FILES
        TIMEOUT 120)
      if(CGNS_BUILD_SHARED)
        set_tests_properties(cgnscheck_${HOFILE}_${_suffix} PROPERTIES
          ENVIRONMENT_MODIFICATION
          "PATH=path_list_prepend:$<$<BOOL:${WIN32}>:$<JOIN:$<TARGET_RUNTIME_DLL_DIRS:cgnscheck>,\;>>")
      endif()
    endforeach()
  endforeach()

  # The coordinate-vs-distribution comparison must FLAG a file whose stored
  # points disagree with the named family.  A check that only ever passes proves
  # nothing, so this asserts the failure directly: strict mode must exit
  # non-zero, while default mode must still succeed -- the coordinates are
  # authoritative, so such a file is conformant and only -s rejects it.
  add_test(NAME cgnscheck_dist_mismatch_strict_fails
           COMMAND cgnscheck -s test_dist_mismatch.cgns)
  set_tests_properties(cgnscheck_dist_mismatch_strict_fails PROPERTIES
    PASS_REGULAR_EXPRESSION "do not match the named distribution"
    FIXTURES_REQUIRED HO_TEST_FILES
    TIMEOUT 120)

  add_test(NAME cgnscheck_dist_wb_bad_strict_fails
           COMMAND cgnscheck -s test_dist_wb_p3_bad.cgns)
  set_tests_properties(cgnscheck_dist_wb_bad_strict_fails PROPERTIES
    PASS_REGULAR_EXPRESSION "do not match the named distribution"
    FIXTURES_REQUIRED HO_TEST_FILES
    TIMEOUT 120)

  add_test(NAME cgnscheck_dist_wbtet_bad_strict_fails
           COMMAND cgnscheck -s test_dist_wbtet_p3_bad.cgns)
  set_tests_properties(cgnscheck_dist_wbtet_bad_strict_fails PROPERTIES
    PASS_REGULAR_EXPRESSION "do not match the named distribution"
    FIXTURES_REQUIRED HO_TEST_FILES
    TIMEOUT 120)

  add_test(NAME cgnscheck_dist_mismatch_default_passes
           COMMAND cgnscheck test_dist_mismatch.cgns)
  set_tests_properties(cgnscheck_dist_mismatch_default_passes PROPERTIES
    PASS_REGULAR_EXPRESSION "do not match the named distribution"
    FIXTURES_REQUIRED HO_TEST_FILES
    TIMEOUT 120)

  # CPEX-0045: Rind_t under GridLocation=InterpolationPoints must be reported.
  # The node's presence is what is non-conformant, whatever its extents, so one
  # file exercises both modes.
  add_test(NAME cgnscheck_ho_rind_flagged
           COMMAND cgnscheck test_ho_rind.cgns)
  set_tests_properties(cgnscheck_ho_rind_flagged PROPERTIES
    PASS_REGULAR_EXPRESSION "Rind_t has no meaning with GridLocation"
    FIXTURES_REQUIRED HO_TEST_FILES
    TIMEOUT 120)

  # CPEX-0045 referential integrity: a FlowSolution_t's InterpolationDegrees
  # names a (basic_element_type, spatialDegree, temporalDegree) triplet with no
  # matching SolutionInterpolation_t in the zone's Family_t. The library's
  # writers never cross-validate this, so only cgnscheck can catch it -- and
  # previously it did not: this rule was an unimplemented TODO asking the
  # operator to verify by hand. Strict mode must error; default mode must still
  # warn, not stay silent, since silence here is indistinguishable from "no
  # such gap exists."
  add_test(NAME cgnscheck_solinterp_mismatch_strict_fails
           COMMAND cgnscheck -s test_solinterp_mismatch.cgns)
  set_tests_properties(cgnscheck_solinterp_mismatch_strict_fails PROPERTIES
    PASS_REGULAR_EXPRESSION "ERROR:CPEX-0045: the zone's Family_t .Fam. carries no SolutionInterpolation_t"
    FIXTURES_REQUIRED HO_TEST_FILES
    TIMEOUT 120)

  add_test(NAME cgnscheck_solinterp_mismatch_default_warns
           COMMAND cgnscheck test_solinterp_mismatch.cgns)
  set_tests_properties(cgnscheck_solinterp_mismatch_default_warns PROPERTIES
    PASS_REGULAR_EXPRESSION "WARNING:CPEX-0045: the zone's Family_t .Fam. carries no SolutionInterpolation_t"
    FIXTURES_REQUIRED HO_TEST_FILES
    TIMEOUT 120)

  # cgnscheck's own get_ho_data_size_list() (commit cd51aa37) rejects a
  # PointList entry that names an element id absent from every Element_t
  # section in the zone. This is NOT redundant with cg_open()'s own
  # validation: verified empirically that a file built this way opens
  # successfully (the library's cgi_ho_datasize_list() walk does not flag an
  # unmatched PointList entry), so this is a genuine, reachable gap only
  # cgnscheck itself closes. Unconditional error in both modes (not gated on
  # -s), so one test covers it.
  add_test(NAME cgnscheck_ptlist_oob_element_flagged
           COMMAND cgnscheck test_ptlist_oob_element.cgns)
  set_tests_properties(cgnscheck_ptlist_oob_element_flagged PROPERTIES
    PASS_REGULAR_EXPRESSION "from ptset PointList not found in Elements_t"
    FIXTURES_REQUIRED HO_TEST_FILES
    TIMEOUT 120)

  # CPEX-0045 separates a normative representability limit from the advisory
  # [0,100] spatial / [0,10] temporal ranges, and forbids strict mode from
  # escalating the advisory ranges to errors: a degree above them is unusual but
  # perfectly legal, and a conformance checker must not fail a legal file. These
  # two entries pin both halves -- the warnings fire, and -s does not promote
  # them. Regression guard: the advisory warnings were once removed entirely in
  # favour of a single representability error and the whole suite stayed green,
  # because nothing exercised them.
  add_test(NAME cgnscheck_high_degree_warns
           COMMAND cgnscheck test_high_degree.cgns)
  set_tests_properties(cgnscheck_high_degree_warns PROPERTIES
    PASS_REGULAR_EXPRESSION "Spatial degree 150 is outside typical range"
    FIXTURES_REQUIRED HO_TEST_FILES
    TIMEOUT 120)

  # Same file under -s: the degree warnings must still be warnings. Asserting
  # the temporal one here (the spatial one is covered above) so the pair covers
  # both ranges across both modes.
  add_test(NAME cgnscheck_high_degree_strict_does_not_escalate
           COMMAND cgnscheck -s test_high_degree.cgns)
  set_tests_properties(cgnscheck_high_degree_strict_does_not_escalate PROPERTIES
    PASS_REGULAR_EXPRESSION "Temporal degree 20 is outside typical range"
    FAIL_REGULAR_EXPRESSION "(ERROR|error).*(Spatial|Temporal) degree"
    FIXTURES_REQUIRED HO_TEST_FILES
    TIMEOUT 120)

  # A PointRange must have exactly 2 points. This fixture was built to
  # exercise check_solution()'s own npts != 2 guard (a CellCenter, not
  # InterpolationPoints, solution with an InterpolationDegrees child bypasses
  # the library's InterpolationPoints-only npts-shape check, cgi_ptset_range)
  # -- but building it surfaced a more serious, unrelated defect: the
  # library's generic cgi_read_ptset() itself (cgns_internals.c), used by
  # every range-type point set in the file format (PointRange,
  # PointRangeDonor, ElementRange -- 1to1 connectivity, holes, BC datasets,
  # subregions, not just FlowSolution_t), computed size_of_patch by
  # unconditionally indexing pnts[i+Idim] without ever checking npts==2,
  # reading past the actual allocation for any corrupted or malformed npts.
  # Confirmed under AddressSanitizer as a real heap-buffer-overflow read at
  # cg_open() time, before cgnscheck ever runs. Fixed at the root in
  # cgi_read_ptset() itself, so cg_open() now rejects this file outright --
  # a strictly earlier and clearer rejection than check_solution()'s own
  # guard would have given, which is why the assertion below is the library's
  # message, not cgnscheck's. (check_solution()'s guard is kept as documented
  # defense in depth: cgi_read_ptset()'s fix closes this specific corruption
  # for every ptset consumer, but a future consumer of solution ptsets that
  # bypasses cgi_read_ptset entirely would still need it.)
  add_test(NAME cgnscheck_ptrange_bad_npts_flagged
           COMMAND cgnscheck test_ptrange_bad_npts.cgns)
  set_tests_properties(cgnscheck_ptrange_bad_npts_flagged PROPERTIES
    PASS_REGULAR_EXPRESSION "Invalid definition of point set .PointRange. .type=PointRange.: expected shape .1, 2., got .1, 1."
    FIXTURES_REQUIRED HO_TEST_FILES
    TIMEOUT 120)

  # Variable-degree (p-adaptation) files: several FlowSolution_t nodes over one
  # zone at different degrees. Like CGNSCHECK_ORDERING_FILES below, these are
  # metadata-only and legitimately report "no element sets found"/"no grid
  # coordinates defined", so they cannot join CGNSCHECK_HO_FILES' blanket
  # FAIL_REGULAR_EXPRESSION "ERROR" -- they assert their specific diagnostic
  # instead. Until now nothing ran cgnscheck against a p-adaptation file at all.
  #
  # This one pins the "no family binding" branch of the three causes CPEX-0045
  # requires a reader to distinguish when a matching SolutionInterpolation_t
  # cannot be found ("no family binding, no family, no matching triplet"). The
  # other two are covered by cgnscheck_solinterp_mismatch_* above; this branch
  # had no coverage.
  add_test(NAME cgnscheck_vardegree_no_family_binding
           COMMAND cgnscheck test_variable_order_cell.cgns)
  set_tests_properties(cgnscheck_vardegree_no_family_binding PROPERTIES
    PASS_REGULAR_EXPRESSION "zone has no FamilyName_t, so no SolutionInterpolation_t can be located"
    FIXTURES_REQUIRED HO_TEST_FILES
    TIMEOUT 120)

  # The PointList variant additionally reaches cgnscheck's own
  # get_ho_data_size_list() element-resolution check, on a p-adaptation file
  # where each solution covers a different element subset.
  add_test(NAME cgnscheck_vardegree_ptlist
           COMMAND cgnscheck test_variable_order_ptlist.cgns)
  set_tests_properties(cgnscheck_vardegree_ptlist PROPERTIES
    PASS_REGULAR_EXPRESSION "from ptset PointList not found in Elements_t"
    FIXTURES_REQUIRED HO_TEST_FILES
    TIMEOUT 120)

  # check_family()'s verbose dump of a SolutionInterpolation_t's Lagrange
  # points used the complete-space cardinality (cg_solution_lagrange_
  # interpolation_size()) as its print loop bound instead of the actual
  # stored count (npts_stored) -- for an incomplete/serendipity space (this
  # fixture: QUAD_4 at degree 2, 8 stored points vs. 9 complete-space), that
  # read one uninitialised double past the buffer cg_solution_interpolation_
  # points_read() actually filled, printing heap garbage as if it were real
  # interpolation coordinates. No existing cgnscheck CTest entry ever passed
  # -v, so this path was completely unexercised; confirmed with valgrind
  # (21 uninitialised-value errors without the fix, 0 with it). This test
  # cannot itself detect the uninitialised read (a plain ctest run has no
  # sanitizer), but it does exercise the path so the new ASan CI job
  # (asan.yml) does.
  add_test(NAME cgnscheck_verbose_serendipity_dump
           COMMAND cgnscheck -v -s test_quad8_sol.cgns)
  set_tests_properties(cgnscheck_verbose_serendipity_dump PROPERTIES
    PASS_REGULAR_EXPRESSION "Parametric Coordinates"
    FIXTURES_REQUIRED HO_TEST_FILES
    TIMEOUT 120)

  add_test(NAME cgnscheck_ho_rind_flagged_strict
           COMMAND cgnscheck -s test_ho_rind.cgns)
  set_tests_properties(cgnscheck_ho_rind_flagged_strict PROPERTIES
    PASS_REGULAR_EXPRESSION "Rind_t has no meaning with GridLocation"
    FIXTURES_REQUIRED HO_TEST_FILES
    TIMEOUT 120)

  # CPEX-0045 S3.2.2: the leading LagrangeControlPoints of an
  # ElementInterpolation_t must be the principal vertices of the linear element
  # in Figure 1 order.  These fixtures all violated it until the generators were
  # corrected, so guard against a silent regression.  They cannot be added to
  # CGNSCHECK_HO_FILES above: they are metadata-only files that legitimately
  # report "no element sets found"/"no grid coordinates defined", which would
  # trip that group's blanket FAIL_REGULAR_EXPRESSION "ERROR".  Asserting on the
  # ordering diagnostic specifically is what this rule needs anyway.
  set(CGNSCHECK_ORDERING_FILES
      test_QUAD_16.cgns        # test_high_order_quad
      test_QUAD_25.cgns        # test_high_order_quad
      test_HEXA_64.cgns        # test_high_order_hexa
      test_HEXA_125.cgns       # test_high_order_hexa
      test_hexa27.cgns         # test_hexa_order2
      test_TETRA_20.cgns       # test_3d_elements (bi-unit simplex)
      test_PENTA_18.cgns       # test_3d_elements (bi-unit simplex)
      test_PYRA_14.cgns        # test_3d_elements (bi-unit pyramid)
      test_error_dimensions.cgns  # test_error_handling
      test_error_rewrite.cgns     # test_error_handling
      test_isoparam_ambig.cgns    # test_error_handling
      test_BAR_3.cgns          # test_high_order_bar (1-D path)
      test_BAR_4.cgns          # test_high_order_bar
      test_BAR_5.cgns          # test_high_order_bar
  )
  set_tests_properties(test_high_order_quad test_high_order_hexa
                       test_hexa_order2 test_3d_elements test_error_handling
                       test_high_order_bar
                       PROPERTIES FIXTURES_SETUP HO_ORDERING_FILES)

  foreach(ORDFILE IN LISTS CGNSCHECK_ORDERING_FILES)
    # Driven through a script wrapper rather than invoking cgnscheck directly:
    # these files exit non-zero for unrelated reasons (see above), which ctest
    # would report as a failure regardless of the rule under test.  The wrapper
    # ignores the exit status and fails only on the ordering diagnostic.
    add_test(NAME cgnscheck_ordering_${ORDFILE}
             COMMAND ${CMAKE_COMMAND}
                     -DCGNSCHECK=$<TARGET_FILE:cgnscheck>
                     -DFIXTURE=${ORDFILE}
                     -P ${CMAKE_CURRENT_SOURCE_DIR}/run_cgnscheck_ordering.cmake)
    set_tests_properties(cgnscheck_ordering_${ORDFILE} PROPERTIES
      FIXTURES_REQUIRED HO_ORDERING_FILES
      TIMEOUT 120)
    if(CGNS_BUILD_SHARED)
      set_tests_properties(cgnscheck_ordering_${ORDFILE} PROPERTIES
        ENVIRONMENT_MODIFICATION
        "PATH=path_list_prepend:$<$<BOOL:${WIN32}>:$<JOIN:$<TARGET_RUNTIME_DLL_DIRS:cgnscheck>,\;>>")
    endif()
  endforeach()

  # cgnslib.c's ElementTypeName[] and cgns_f.F90's ElementTypeName DATA
  # statement are two hand-maintained lists of the same NofValidElementTypes
  # strings; nothing else checks they stay in sync (the C side's own
  # _Static_assert on array length says nothing about Fortran). A pure
  # source-level comparison, so it needs no built binary and runs regardless
  # of Fortran being enabled to build.
  if (CGNS_ENABLE_FORTRAN)
    add_test(NAME compare_element_type_names
             COMMAND ${CMAKE_COMMAND}
                     -DCGNSLIB_C=${CMAKE_CURRENT_SOURCE_DIR}/../cgnslib.c
                     -DCGNS_F90=${CMAKE_CURRENT_SOURCE_DIR}/../cgns_f.F90
                     -P ${CMAKE_CURRENT_SOURCE_DIR}/compare_element_type_names.cmake)
  endif()

  # cgnscheck resolves the SolutionInterpolation_t per cell type a block
  # covers (boundary sections excluded), names which cause leaves a basis
  # unresolved, and reports CharacteristicLength and CartesianMonomialsPascal
  # misuse.  Each fixture is an error under -s and a warning otherwise, except
  # UserDefined, which only warns that validation was not performed.
  set_tests_properties(test_cgnscheck_ho_resolve PROPERTIES FIXTURES_SETUP HO_RESOLVE_FILES)
  set(HO_RESOLVE_TESTS cgnscheck_ho_resolve_userdef_strict)
  foreach(_c "bnd_cmp|ERROR:CPEX-0045 v4 sec:cartesian-modal|WARNING:InterpolationMetadata/CharacteristicLength is normally required"
             "hetero_missing|ERROR:no SolutionInterpolation_t block exists.*HEXA_8|WARNING:no SolutionInterpolation_t block found.*HEXA_8"
             "no_family|ERROR:CPEX-0045: the zone's FamilyName_t names .Missing.|WARNING:CPEX-0045: the zone's FamilyName_t names .Missing."
             "charlen_absent|ERROR:CPEX-0045 v4: InterpolationMetadata/CharacteristicLength is present|WARNING:InterpolationMetadata/CharacteristicLength is present"
             "cmp_surface|ERROR:SolutionInterpolation .TriP1.: CartesianMonomialsPascal requires|WARNING:SolutionInterpolation .TriP1.: CartesianMonomialsPascal requires")
    string(REPLACE "|" ";" _l "${_c}")
    list(GET _l 0 _n)
    list(GET _l 1 _s)
    list(GET _l 2 _d)
    add_test(NAME cgnscheck_ho_resolve_${_n}_strict COMMAND cgnscheck -s test_ho_res_${_n}.cgns)
    set_tests_properties(cgnscheck_ho_resolve_${_n}_strict PROPERTIES
      PASS_REGULAR_EXPRESSION "${_s}" FIXTURES_REQUIRED HO_RESOLVE_FILES TIMEOUT 120)
    add_test(NAME cgnscheck_ho_resolve_${_n}_default COMMAND cgnscheck test_ho_res_${_n}.cgns)
    set_tests_properties(cgnscheck_ho_resolve_${_n}_default PROPERTIES
      PASS_REGULAR_EXPRESSION "${_d}" FAIL_REGULAR_EXPRESSION "ERROR"
      FIXTURES_REQUIRED HO_RESOLVE_FILES TIMEOUT 120)
    list(APPEND HO_RESOLVE_TESTS cgnscheck_ho_resolve_${_n}_strict cgnscheck_ho_resolve_${_n}_default)
  endforeach()
  add_test(NAME cgnscheck_ho_resolve_userdef_strict COMMAND cgnscheck -s test_ho_res_userdef.cgns)
  set_tests_properties(cgnscheck_ho_resolve_userdef_strict PROPERTIES
    PASS_REGULAR_EXPRESSION "InterpolationType is UserDefined"
    FAIL_REGULAR_EXPRESSION "ERROR|Invalid InterpolationType"
    FIXTURES_REQUIRED HO_RESOLVE_FILES TIMEOUT 120)
  if(CGNS_BUILD_SHARED)
    set_tests_properties(${HO_RESOLVE_TESTS} PROPERTIES ENVIRONMENT_MODIFICATION
      "PATH=path_list_prepend:$<$<BOOL:${WIN32}>:$<JOIN:$<TARGET_RUNTIME_DLL_DIRS:cgnscheck>,\;>>")
  endif()

  # ControlPointDistribution at the degrees where the named family is fully
  # determined (test_distribution_nodes): WarpAndBlend at p=4, the first degree
  # at which the blending parameter alpha moves nodes, and GaussLegendre.  The
  # alpha=0 sets and the GLL-named-GaussLegendre set must be flagged -- a
  # warning by default, an error under -s; the correct sets must pass strict
  # mode with the comparison actually performed.
  set_tests_properties(test_distribution_nodes PROPERTIES FIXTURES_SETUP DIST_NODE_FILES)
  set(DIST_NODE_TESTS)
  foreach(_c "wb_p4_a0|Tri|WarpAndBlend at degree 4"
             "wbtet_p4_a0|Tet|WarpAndBlend at degree 4"
             "gl_quad_p3_gll|Quad|GaussLegendre at degree 3")
    string(REPLACE "|" ";" _l "${_c}")
    list(GET _l 0 _n)
    list(GET _l 1 _node)
    list(GET _l 2 _what)
    set(_msg "SolutionInterpolation .${_node}.: the stored control points do not match the named distribution ${_what}")
    add_test(NAME cgnscheck_dist_${_n}_strict COMMAND cgnscheck -s test_dist_${_n}.cgns)
    set_tests_properties(cgnscheck_dist_${_n}_strict PROPERTIES
      PASS_REGULAR_EXPRESSION "ERROR:${_msg}"
      FIXTURES_REQUIRED DIST_NODE_FILES TIMEOUT 120)
    add_test(NAME cgnscheck_dist_${_n}_default COMMAND cgnscheck test_dist_${_n}.cgns)
    set_tests_properties(cgnscheck_dist_${_n}_default PROPERTIES
      PASS_REGULAR_EXPRESSION "WARNING:${_msg}" FAIL_REGULAR_EXPRESSION "ERROR"
      FIXTURES_REQUIRED DIST_NODE_FILES TIMEOUT 120)
    list(APPEND DIST_NODE_TESTS cgnscheck_dist_${_n}_strict cgnscheck_dist_${_n}_default)
  endforeach()
  foreach(_n wb_p4_rev wbtet_p4 gl_quad_p3 gl_hexa_p2)
    add_test(NAME cgnscheck_dist_${_n}_strict_passes COMMAND cgnscheck -s test_dist_${_n}.cgns)
    set_tests_properties(cgnscheck_dist_${_n}_strict_passes PROPERTIES
      FAIL_REGULAR_EXPRESSION "ERROR|do not match|not performed|control points are stored"
      FIXTURES_REQUIRED DIST_NODE_FILES TIMEOUT 120)
    list(APPEND DIST_NODE_TESTS cgnscheck_dist_${_n}_strict_passes)
  endforeach()

  # An incomplete (serendipity) point set with a named distribution: the
  # generated family is the complete lattice, so the comparison must be
  # reported as not performed -- never as a mismatch, which -s would make an
  # error.
  set_tests_properties(test_cpex45_review PROPERTIES FIXTURES_SETUP CPEX45_REVIEW_FILES)
  foreach(MODE default strict)
    if (MODE STREQUAL "strict")
      set(_args -s)
    else()
      set(_args)
    endif()
    add_test(NAME cgnscheck_cpex45_serendip_${MODE}
             COMMAND cgnscheck ${_args} cpex45_serendip_dist.cgns)
    set_tests_properties(cgnscheck_cpex45_serendip_${MODE} PROPERTIES
      PASS_REGULAR_EXPRESSION "not performed"
      FAIL_REGULAR_EXPRESSION "ERROR|do not match"
      FIXTURES_REQUIRED CPEX45_REVIEW_FILES TIMEOUT 120)
    list(APPEND DIST_NODE_TESTS cgnscheck_cpex45_serendip_${MODE})
  endforeach()

  # IsoParametric does not resolve for a TRI_9 element (no defined space):
  # an error under -s, a warning otherwise -- never a silent pass.
  add_test(NAME cgnscheck_cpex45_iso_tri9_strict
           COMMAND cgnscheck -s cpex45_iso_tri9.cgns)
  set_tests_properties(cgnscheck_cpex45_iso_tri9_strict PROPERTIES
    PASS_REGULAR_EXPRESSION "ERROR:the IsoParametric SolutionInterpolation_t.*does not resolve for TRI_9"
    FIXTURES_REQUIRED CPEX45_REVIEW_FILES TIMEOUT 120)
  add_test(NAME cgnscheck_cpex45_iso_tri9_default
           COMMAND cgnscheck cpex45_iso_tri9.cgns)
  set_tests_properties(cgnscheck_cpex45_iso_tri9_default PROPERTIES
    PASS_REGULAR_EXPRESSION "WARNING:the IsoParametric SolutionInterpolation_t.*does not resolve for TRI_9"
    FIXTURES_REQUIRED CPEX45_REVIEW_FILES TIMEOUT 120)
  list(APPEND DIST_NODE_TESTS cgnscheck_cpex45_iso_tri9_strict
                              cgnscheck_cpex45_iso_tri9_default)

  # TimeSlab: a conforming space-time file passes -s; a missing TimeSlab and
  # a step time outside the slab are errors under -s and warnings otherwise.
  add_test(NAME cgnscheck_cpex45_slab_ok_strict
           COMMAND cgnscheck -s cpex45_slab_ok.cgns)
  set_tests_properties(cgnscheck_cpex45_slab_ok_strict PROPERTIES
    PASS_REGULAR_EXPRESSION "TimeSlab present"
    FAIL_REGULAR_EXPRESSION "ERROR"
    FIXTURES_REQUIRED CPEX45_REVIEW_FILES TIMEOUT 120)
  list(APPEND DIST_NODE_TESTS cgnscheck_cpex45_slab_ok_strict)
  foreach(_case missing outside)
    if (_case STREQUAL "missing")
      set(_msg "TimeSlab is .* absent")
    else()
      set(_msg "lies outside TimeSlab")
    endif()
    add_test(NAME cgnscheck_cpex45_slab_${_case}_strict
             COMMAND cgnscheck -s cpex45_slab_${_case}.cgns)
    set_tests_properties(cgnscheck_cpex45_slab_${_case}_strict PROPERTIES
      PASS_REGULAR_EXPRESSION "ERROR:.*${_msg}"
      FIXTURES_REQUIRED CPEX45_REVIEW_FILES TIMEOUT 120)
    add_test(NAME cgnscheck_cpex45_slab_${_case}_default
             COMMAND cgnscheck cpex45_slab_${_case}.cgns)
    set_tests_properties(cgnscheck_cpex45_slab_${_case}_default PROPERTIES
      PASS_REGULAR_EXPRESSION "WARNING:.*${_msg}"
      FAIL_REGULAR_EXPRESSION "ERROR"
      FIXTURES_REQUIRED CPEX45_REVIEW_FILES TIMEOUT 120)
    list(APPEND DIST_NODE_TESTS cgnscheck_cpex45_slab_${_case}_strict
                                cgnscheck_cpex45_slab_${_case}_default)
  endforeach()

  # Legal files cgnscheck must not fail: a Null InterpolationType and a modal
  # node at a degree whose Lagrange count would overflow; an IsoParametric
  # reference that resolves per element, not at the family level.
  foreach(_case null isoamb)
    add_test(NAME cgnscheck_cpex45_chk_${_case}_strict
             COMMAND cgnscheck -s cpex45_chk_${_case}.cgns)
    set_tests_properties(cgnscheck_cpex45_chk_${_case}_strict PROPERTIES
      PASS_REGULAR_EXPRESSION "checking complete"
      FAIL_REGULAR_EXPRESSION "ERROR"
      FIXTURES_REQUIRED CPEX45_REVIEW_FILES TIMEOUT 120)
    list(APPEND DIST_NODE_TESTS cgnscheck_cpex45_chk_${_case}_strict)
  endforeach()

  # The CPEX-0045 v4 worked example (sec:worked-example), as written by the
  # spec's own listing, must validate cleanly in both modes.
  set_tests_properties(test_worked_example PROPERTIES FIXTURES_SETUP WORKED_EXAMPLE_FILE)
  foreach(MODE default strict)
    if (MODE STREQUAL "strict")
      set(_args -s)
    else()
      set(_args)
    endif()
    add_test(NAME cgnscheck_worked_example_${MODE}
             COMMAND cgnscheck ${_args} test_worked_example.cgns)
    set_tests_properties(cgnscheck_worked_example_${MODE} PROPERTIES
      FAIL_REGULAR_EXPRESSION "ERROR"
      FIXTURES_REQUIRED WORKED_EXAMPLE_FILE TIMEOUT 120)
    list(APPEND DIST_NODE_TESTS cgnscheck_worked_example_${MODE})
  endforeach()
  if(CGNS_BUILD_SHARED)
    set_tests_properties(${DIST_NODE_TESTS} PROPERTIES ENVIRONMENT_MODIFICATION
      "PATH=path_list_prepend:$<$<BOOL:${WIN32}>:$<JOIN:$<TARGET_RUNTIME_DLL_DIRS:cgnscheck>,\;>>")
  endif()

  # Every cgnscheck test needs the DLL directory on PATH for a Windows shared
  # build.  Omitting a test here does not fail it cleanly: the loader cannot
  # find cgns.dll, Windows raises a modal error dialog, and the test blocks
  # until ctest kills it at its timeout with no output at all.
  if(CGNS_BUILD_SHARED)
    set_tests_properties(cgnscheck_dist_mismatch_strict_fails
                         cgnscheck_dist_wb_bad_strict_fails
                         cgnscheck_dist_wbtet_bad_strict_fails
                         cgnscheck_dist_mismatch_default_passes
                         cgnscheck_ho_rind_flagged
                         cgnscheck_ho_rind_flagged_strict
                         cgnscheck_solinterp_mismatch_strict_fails
                         cgnscheck_solinterp_mismatch_default_warns
                         cgnscheck_ptlist_oob_element_flagged
                         cgnscheck_verbose_serendipity_dump
                         cgnscheck_high_degree_warns
                         cgnscheck_high_degree_strict_does_not_escalate
                         cgnscheck_vardegree_no_family_binding
                         cgnscheck_vardegree_ptlist
                         cgnscheck_ptrange_bad_npts_flagged
      PROPERTIES ENVIRONMENT_MODIFICATION
      "PATH=path_list_prepend:$<$<BOOL:${WIN32}>:$<JOIN:$<TARGET_RUNTIME_DLL_DIRS:cgnscheck>,\;>>")
  endif()

  # Conditionally add the fortran tests
  if (CGNS_ENABLE_FORTRAN)
    foreach(TARGETNAME ${FORTRAN_TESTS_LIST})
      add_test(NAME ${TARGETNAME} COMMAND ${TARGETNAME})
      # On windows help ctest to find the required dlls
      if(CGNS_BUILD_SHARED)
        set_tests_properties(${TARGETNAME} PROPERTIES ENVIRONMENT_MODIFICATION
          "PATH=path_list_prepend:$<$<BOOL:${WIN32}>:$<JOIN:$<TARGET_RUNTIME_DLL_DIRS:${TARGETNAME}>,\;>>")
      endif()
    endforeach()

  endif (CGNS_ENABLE_FORTRAN)
endif (CGNS_ENABLE_TESTS)
