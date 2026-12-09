let () =
  Fuzz_lib.run
    ~seed:(Fuzz_lib.env_int "WEI_FUZZ_SEED" 0)
    ~seconds:(Fuzz_lib.env_float "WEI_FUZZ_SECONDS" 60.0)
