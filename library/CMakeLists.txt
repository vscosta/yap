set (LIBRARY_PL
INDEX.yap
  apply.yap
  apply_macros.yap
  arg.yap
  assoc.yap
  atts.yap
  avl.yap
  bhash.yap
  charsio.yap
  clauses.yap
  coinduction.yap
  completer.yap
  dbqueues.yap
  dbusage.yap
  dgraphs.yap
  exo_interval.yap
  expand_macros.yap
  gensym.yap
  hacks.yap
  heaps.yap
  lambda.pl
  lineutils.yap
  listing.yap
  lists.yap
  log2md.yap
  nb.yap
  occurs.yap
  ordsets.yap
  mapargs.yap
  maplist.yap
  maputils.yap
  prandom.yap
  queues.yap
  random.yap
  range.yap
  rbtrees.yap
  regexp.yap
  readutil.yap
  rltree.yap
  sockets.yap
  splay.yap
  stringutils.yap
  system.yap
  terms.yap
  tries.yap
  itries.yap
  timeout.yap
  trees.yap
  ugraphs.yap
  undgraphs.yap
  varnumbers.yap
  wdgraphs.yap
  wgraphs.yap
  wundgraphs.yap
   ytest.yap
   c_alarms.yap
  flags.yap
  block_diagram.yap
  )

  foreach (filename ${LIBRARY_PL})
  add_custom_COMMAND(OUTPUT  ${CMAKE_BINARY_DIR}/cc/library/${filename}.cpp 
    COMMAND yap-bin -l ${CMAKE_SOURCE_DIR}/docs/filter.yap -z main -- ${filename}> ${outfile}
    DEPENDS ${filename}
  )
    list(APPEND PL_TARGETS ${CMAKE_BINARY_DIR}/cc/library/${filename}.cpp )
  endforeach()

  add_custom_target(library_docs
  DEPENDS ${PL_TARGETS}
  )

list(APPEND PL_SOURCES ${LIBRARY_PL})

add_subdirectory(dialect)
add_subdirectory(clp)
MY_add_subdirectory(matlab)
add_subdirectory(matrix)
add_subdirectory(random)
add_subdirectory(regex)
add_subdirectory(rltree)
add_subdirectory(system)
add_subdirectory(tries)
MY_add_subdirectory(ytest)
		
include_directories("dialect/swi")

install(FILES ${LIBRARY_PL}
  DESTINATION ${YAP_INSTALL_DATADIR}      
  )

  add_to_dir (LIBRARY_PL YAP_INSTALL_DATADIR )
