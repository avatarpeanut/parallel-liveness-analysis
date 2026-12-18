MPL=mpl

main: *.sml *.mlb lib
	$(MPL) -default-type int64 -default-type word64 main.mlb

test: *.sml *.mlb lib
	$(MPL) -default-type int64 -default-type word64 test.mlb

lib:
	smlpkg sync

bench: *.sml *.mlb lib
	$(MPL) -default-type int64 -default-type word64 bench.mlb

probe: *.sml *.mlb lib
	$(MPL) -default-type int64 -default-type word64 probe.mlb

hybrid: *.sml *.mlb lib
	$(MPL) -default-type int64 -default-type word64 hybrid.mlb
