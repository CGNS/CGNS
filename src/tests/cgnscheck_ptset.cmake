# Writes a file with test_ptset_cgnscheck and checks what cgnscheck reports
# for it.  Run with -DGEN=<test_ptset_cgnscheck> -DCGNSCHECK=<cgnscheck>
# -DKIND=ascending|reversed|oldsize -DTYPE=adf|hdf5 -DFILE=<file to write>.

execute_process(COMMAND "${GEN}" ${KIND} "${FILE}" ${TYPE}
                RESULT_VARIABLE result OUTPUT_VARIABLE output ERROR_VARIABLE output)
if(NOT result EQUAL 0)
  message(FATAL_ERROR "writing ${FILE} failed (${result}):\n${output}")
endif()

execute_process(COMMAND "${CGNSCHECK}" "${FILE}"
                RESULT_VARIABLE result OUTPUT_VARIABLE output ERROR_VARIABLE output)
file(REMOVE "${FILE}")

string(REGEX MATCHALL "reversed ranges are deprecated" deprecated "${output}")
list(LENGTH deprecated ndeprecated)

if(KIND STREQUAL "oldsize")
  # cg_open rejects the file; cgnscheck lists the arrays that cause it
  if(result EQUAL 0)
    message(FATAL_ERROR "cgnscheck accepted old-size arrays:\n${output}")
  endif()
  foreach(array "/Base/Zone/Sol/Pressure"
                "/Base/Zone/ZoneBC/KMin/Data/DirichletData/Pressure")
    string(FIND "${output}"
           "${array} holds 9 values, its PointRange covers 25" found)
    if(found EQUAL -1)
      message(FATAL_ERROR "cgnscheck did not list ${array}:\n${output}")
    endif()
  endforeach()
  string(REGEX MATCHALL " holds 9 values" listed "${output}")
  list(LENGTH listed nlisted)
  if(NOT nlisted EQUAL 3)   # the cg_open error and the two arrays
    message(FATAL_ERROR "cgnscheck listed the wrong arrays:\n${output}")
  endif()
else()
  if(NOT result EQUAL 0)
    message(FATAL_ERROR "cgnscheck failed (${result}):\n${output}")
  endif()
  if(output MATCHES "ERROR")
    message(FATAL_ERROR "cgnscheck reported an error:\n${output}")
  endif()
  # one warning each for the BC, connection, hole, subregion, particle
  # solution and the point-set FlowSolution_t and DiscreteData_t; a deprecated
  # range is not an error
  if(KIND STREQUAL "reversed")
    set(expected 7)
  else()
    set(expected 0)
  endif()
  if(NOT ndeprecated EQUAL expected)
    message(FATAL_ERROR "expected ${expected} reversed-range warnings, "
            "got ${ndeprecated}:\n${output}")
  endif()
endif()
