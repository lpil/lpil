-module(gloss_test_ffi).

-export([make_directory/1]).

make_directory(Path) ->
    case file:make_dir(Path) of
        ok -> {ok, nil};
        {error, Reason} -> {error, Reason}
    end.
