import lustre/element
import simplifile
import website/page

pub fn main() -> Nil {
  let assert Ok(_) =
    simplifile.copy_directory("priv/assets/styles", "out/styles")
  let assert Ok(_) =
    simplifile.copy("priv/assets/Teletext50.woff2", "out/Teletext50.woff2")
  let assert Ok(_) =
    simplifile.copy(
      "priv/assets/Teletext50-ultracondensed.woff2",
      "out/Teletext50-ultracondensed.woff2",
    )

  let home = page.home() |> element.to_document_string
  let assert Ok(_) = simplifile.write("out/index.html", home)
  Nil
}
