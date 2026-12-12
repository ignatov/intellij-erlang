-compile(no_auto_import).
-include("IllegalGuardNoAutoImportHeaderOtherImport.hrl").
-export([f/1]).

f(X) when <error descr="Illegal guard expression">abs(X)</error> > 0 -> ok.
