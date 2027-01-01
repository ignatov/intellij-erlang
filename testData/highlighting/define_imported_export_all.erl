-module(define_imported_export_all).
-compile(export_all).
-import(lists, [map/2]).
<error descr="Defining imported function 'map/2'">map</error>(_, _) -> ok.
