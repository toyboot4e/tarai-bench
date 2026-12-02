test:
    cabal test --test-show-details=direct

bench *args:
    cabal bench --benchmark-options='--output bench.html {{args}}'
    open bench.html
