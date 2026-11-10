:- bundle(lpdoc).
version('5.0.0').
depends([core]).
alias_paths([
    lpdoc = 'src',
    library = 'lib',
    lpdoc_etc = 'etc'
]).
cmd('lpdoc', [main='cmds/lpdoccl']).
lib('src').
lib('lib').
test_dir('src').
manual('lpdoc', [main='doc/reference/SETTINGS.pl']).
manual('lpdoc_devel', [main='doc/internals/SETTINGS.pl']).

