let%expect_test "a temporary directory is removed, but not what a link leads to"
    =
  Fs.with_temporary_directory ~prefix:"clam-fs" @@ fun outside ->
  Fs.write Path.(outside / "kept") "";
  let inside =
    Fs.with_temporary_directory ~prefix:"clam-fs" @@ fun inside ->
    Fs.make_directory Path.(inside / "a" / "b");
    Fs.write Path.(inside / "a" / "b" / "file") "";
    Fs.symlink ~target:outside Path.(inside / "a" / "outside");
    inside
  in
  Format.printf "inside: %b, outside: %b, kept: %b@." (Fs.exists inside)
    (Fs.exists outside)
    (Fs.exists Path.(outside / "kept"));
  [%expect {| inside: false, outside: true, kept: true |}]
