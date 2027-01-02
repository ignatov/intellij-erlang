test() ->
  maybe
    ok ?= case 1 of
            1 -> 1
          end,
    ok ?=
      case 1 of
        1 -> 1
      end,
    ok
  end.
