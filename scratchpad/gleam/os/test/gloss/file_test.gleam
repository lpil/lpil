import gleam/option
import gloss/file
import gloss/os
import gloss/path

pub fn current_working_directory_test() {
  let assert Ok(path) = file.current_working_directory()
  assert path.is_absolute(path)
}

pub fn canonicalise_test() {
  let assert Ok(path) = file.canonicalise("src")
  assert path.is_absolute(path)
}

pub fn canonicalise_does_not_exist_test() {
  let assert Ok(cwd) = file.current_working_directory()
  let assert Error(file.OperationFailed(code:, operation:, path:)) =
    file.canonicalise("does-not-exist/wibble")
  assert path == path.join(cwd, "does-not-exist")
  assert code == os.Enoent
  assert operation == file.Read
}

pub fn canonicalise_symlink_loop_test() {
  let assert Ok(cwd) = file.current_working_directory()
  assert file.canonicalise("fixtures/symlink-loop/a")
    == Error(file.OperationFailed(
      code: os.Eloop,
      operation: file.Read,
      path: path.join(cwd, "fixtures/symlink-loop/b"),
    ))
}

pub fn canonicalise_symlink_ascend_beyond_root_test() {
  let assert Ok(cwd) = file.current_working_directory()
  assert file.canonicalise("fixtures/symlink-ascend-beyond-root/link")
    == Error(file.OperationFailed(
      code: os.Enoent,
      operation: file.Read,
      path: option.unwrap(path.parts(cwd).prefix, "") <> "/..",
    ))
}

pub fn canonicalise_symlink_chain_test() {
  let assert Ok(cwd) = file.current_working_directory()
  assert file.canonicalise("fixtures/symlink-chain/00")
    == Error(file.OperationFailed(
      code: os.Eloop,
      operation: file.Read,
      path: path.join(cwd, "fixtures/symlink-chain/32"),
    ))
}

pub fn canonicalise_symlink_dot_dot_test() {
  let assert Ok(cwd) = file.current_working_directory()
  assert file.canonicalise("fixtures/symlink-dot-dot/link")
    == Ok(path.join(cwd, "fixtures/symlink-dot-dot/a/c/d"))
}

pub fn canonicalise_symlink_dot_test() {
  let assert Ok(cwd) = file.current_working_directory()
  assert file.canonicalise("fixtures/symlink-dot/a")
    == Ok(path.join(cwd, "fixtures/symlink-dot/b"))
}

pub fn read_ok_test() {
  assert file.read_bits("fixtures/the-movie/hello-joe.txt", file.unrestricted)
    == Ok(<<"Hello Mike!\n">>)
}

pub fn canonicalise_empty_test() {
  let assert Ok(cwd) = file.current_working_directory()
  assert file.canonicalise("") == Ok(cwd)
}

pub fn canonicalise_dot_test() {
  let assert Ok(cwd) = file.current_working_directory()
  assert file.canonicalise(".") == Ok(cwd)
}

pub fn canonicalise_leading_dot_test() {
  let assert Ok(cwd) = file.current_working_directory()
  assert file.canonicalise("./src") == Ok(path.join(cwd, "src"))
}

pub fn canonicalise_trailing_slash_test() {
  let assert Ok(cwd) = file.current_working_directory()
  assert file.canonicalise("src/") == Ok(path.join(cwd, "src"))
}

pub fn canonicalise_repeated_slash_test() {
  let assert Ok(cwd) = file.current_working_directory()
  assert file.canonicalise("src//gloss") == Ok(path.join(cwd, "src/gloss"))
}

pub fn canonicalise_dot_dot_test() {
  let assert Ok(cwd) = file.current_working_directory()
  assert file.canonicalise("src/../src") == Ok(path.join(cwd, "src"))
}

pub fn canonicalise_leading_dot_dot_test() {
  let assert Ok(cwd) = file.current_working_directory()
  let assert Ok(parent) = path.parent(cwd)
  assert file.canonicalise("..") == Ok(parent)
}

pub fn canonicalise_root_test() {
  assert file.canonicalise("/") == Ok("/")
}

pub fn canonicalise_absolute_test() {
  let assert Ok(cwd) = file.current_working_directory()
  assert file.canonicalise(cwd) == Ok(cwd)
}

pub fn canonicalise_ascend_beyond_root_test() {
  assert file.canonicalise("/..")
    == Error(file.OperationFailed(
      code: os.Enoent,
      operation: file.Read,
      path: "/..",
    ))
}

pub fn canonicalise_dot_dot_after_missing_test() {
  let assert Ok(cwd) = file.current_working_directory()
  assert file.canonicalise("does-not-exist/..")
    == Error(file.OperationFailed(
      code: os.Enoent,
      operation: file.Read,
      path: path.join(cwd, "does-not-exist"),
    ))
}

pub fn canonicalise_file_as_directory_test() {
  let assert Ok(cwd) = file.current_working_directory()
  assert file.canonicalise("fixtures/the-movie/hello-joe.txt/x")
    == Error(file.OperationFailed(
      code: os.Enotdir,
      operation: file.Read,
      path: path.join(cwd, "fixtures/the-movie/hello-joe.txt/x"),
    ))
}

pub fn canonicalise_symlink_chain_at_limit_test() {
  let assert Ok(cwd) = file.current_working_directory()
  assert file.canonicalise("fixtures/symlink-chain/01")
    == Error(file.OperationFailed(
      code: os.Enoent,
      operation: file.Read,
      path: path.join(cwd, "fixtures/symlink-chain/33"),
    ))
}

pub fn canonicalise_symlink_self_test() {
  let assert Ok(cwd) = file.current_working_directory()
  assert file.canonicalise("fixtures/symlink-self/link")
    == Error(file.OperationFailed(
      code: os.Eloop,
      operation: file.Read,
      path: path.join(cwd, "fixtures/symlink-self/link"),
    ))
}

pub fn canonicalise_symlink_dangling_test() {
  let assert Ok(cwd) = file.current_working_directory()
  assert file.canonicalise("fixtures/symlink-dangling/link")
    == Error(file.OperationFailed(
      code: os.Enoent,
      operation: file.Read,
      path: path.join(cwd, "fixtures/symlink-dangling/does-not-exist"),
    ))
}

pub fn canonicalise_symlink_directory_test() {
  let assert Ok(cwd) = file.current_working_directory()
  assert file.canonicalise("fixtures/symlink-directory/dir/hello-joe.txt")
    == Ok(path.join(cwd, "fixtures/the-movie/hello-joe.txt"))
}

pub fn canonicalise_symlink_dot_dot_relative_to_link_test() {
  let assert Ok(cwd) = file.current_working_directory()
  assert file.canonicalise("fixtures/symlink-dot-dot/a/link")
    == Error(file.OperationFailed(
      code: os.Enoent,
      operation: file.Read,
      path: path.join(cwd, "fixtures/symlink-dot-dot/c"),
    ))
}

pub fn canonicalise_symlink_absolute_test() {
  let assert Ok(cwd) = file.current_working_directory()
  let assert Ok(result) = file.canonicalise("fixtures/symlink-absolute/root")
  assert path.parts(result)
    == path.Parts(prefix: path.parts(cwd).prefix, rooted: True, components: [])
}

pub fn canonicalise_symlink_absolute_missing_test() {
  assert file.canonicalise("fixtures/symlink-absolute/missing")
    == Error(file.OperationFailed(
      code: os.Enoent,
      operation: file.Read,
      path: "/gloss-does-not-exist",
    ))
}

pub fn canonicalise_symlink_absolute_ascend_beyond_root_test() {
  assert file.canonicalise("fixtures/symlink-absolute/root/..")
    == Error(file.OperationFailed(
      code: os.Enoent,
      operation: file.Read,
      path: "/..",
    ))
}

pub fn read_missing_test() {
  assert file.read_bits("fixtures/does-not-exist", file.unrestricted)
    == Error(file.OperationFailed(
      code: os.Enoent,
      operation: file.Read,
      path: "fixtures/does-not-exist",
    ))
}

pub fn read_directory_test() {
  assert file.read_bits("fixtures", file.unrestricted)
    == Error(file.OperationFailed(
      code: os.Eisdir,
      operation: file.Read,
      path: "fixtures",
    ))
}

pub fn read_empty_test() {
  let path = "tmp/read_empty_test"
  assert file.write(path, file.unrestricted, "") == Ok(Nil)
  assert file.read_bits(path, file.unrestricted) == Ok(<<>>)
  assert file.delete(path, file.unrestricted) == Ok(Nil)
}

pub fn write_round_trip_test() {
  let path = "tmp/write_round_trip_test"
  assert file.write(path, file.unrestricted, "Hello, Joe!") == Ok(Nil)
  assert file.read_bits(path, file.unrestricted) == Ok(<<"Hello, Joe!">>)
  assert file.delete(path, file.unrestricted) == Ok(Nil)
}

pub fn write_overwrites_test() {
  let path = "tmp/write_overwrites_test"
  assert file.write(path, file.unrestricted, "first, longer") == Ok(Nil)
  assert file.write(path, file.unrestricted, "second") == Ok(Nil)
  assert file.read_bits(path, file.unrestricted) == Ok(<<"second">>)
  assert file.delete(path, file.unrestricted) == Ok(Nil)
}

pub fn write_unicode_test() {
  let path = "tmp/write_unicode_test"
  let contents = "héllo 🌍 ☃"
  assert file.write(path, file.unrestricted, contents) == Ok(Nil)
  assert file.read_bits(path, file.unrestricted) == Ok(<<contents:utf8>>)
  assert file.delete(path, file.unrestricted) == Ok(Nil)
}

pub fn write_missing_directory_test() {
  assert file.write("tmp/nope/file", file.unrestricted, "")
    == Error(file.OperationFailed(
      code: os.Enoent,
      operation: file.Write,
      path: "tmp/nope/file",
    ))
}

pub fn write_directory_test() {
  assert file.write("tmp", file.unrestricted, "")
    == Error(file.OperationFailed(
      code: os.Eisdir,
      operation: file.Write,
      path: "tmp",
    ))
}

pub fn delete_file_test() {
  let path = "tmp/delete_file_test"
  assert file.write(path, file.unrestricted, "") == Ok(Nil)
  assert file.delete(path, file.unrestricted) == Ok(Nil)
  assert file.read_bits(path, file.unrestricted)
    == Error(file.OperationFailed(code: os.Enoent, operation: file.Read, path:))
}

pub fn delete_missing_test() {
  let path = "tmp/delete_missing_test"
  assert file.delete(path, file.unrestricted)
    == Error(file.OperationFailed(
      code: os.Enoent,
      operation: file.Delete,
      path:,
    ))
}

pub fn delete_non_empty_directory_test() {
  let dir = "tmp/delete_non_empty_directory_test"
  let path = dir <> "/file"
  assert make_directory(dir) == Ok(Nil)
  assert file.write(path, file.unrestricted, "") == Ok(Nil)
  assert file.delete(dir, file.unrestricted) == Ok(Nil)
  assert file.read_bits(path, file.unrestricted)
    == Error(file.OperationFailed(code: os.Enoent, operation: file.Read, path:))
}

// TODO: remove
@external(erlang, "gloss_test_ffi", "make_directory")
fn make_directory(path: String) -> Result(Nil, os.PosixError)

pub fn change_working_directory_missing_test() {
  assert file.change_working_directory("does-not-exist", file.unrestricted)
    == Error(file.OperationFailed(
      code: os.Enoent,
      operation: file.Open,
      path: "does-not-exist",
    ))
}

pub fn change_working_directory_file_test() {
  let path = "fixtures/the-movie/hello-joe.txt"
  assert file.change_working_directory(path, file.unrestricted)
    == Error(file.OperationFailed(code: os.Enotdir, operation: file.Open, path:))
}

pub fn change_working_directory_same_test() {
  let assert Ok(cwd) = file.current_working_directory()
  assert file.change_working_directory(cwd, file.unrestricted) == Ok(Nil)
  assert file.current_working_directory() == Ok(cwd)
}
