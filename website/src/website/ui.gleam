import lustre/attribute
import lustre/element.{type Element}
import lustre/element/html

pub fn base_layout(page_content: List(Element(a))) -> Element(a) {
  // let metatag = fn(property, content) {
  //   html.meta([
  //     attribute.attribute("property", property),
  //     attribute.attribute("content", content),
  //   ])
  // }

  let head_elements = [
    html.meta([attribute.attribute("charset", "utf-8")]),
    html.meta([
      attribute.attribute("content", "width=device-width"),
      attribute.name("viewport"),
    ]),
    html.link([
      attribute.href("/images/lucy/lucy.svg"),
      attribute.rel("shortcut icon"),
    ]),
    // html.link([
    //   attribute.attribute("title", "Gleam"),
    //   attribute.href(ctx.hostname <> "/feed.xml"),
    //   attribute.rel("alternate"),
    //   attribute.type_("application/atom+xml"),
    // ]),
    // html.title([], page.meta_title),
    // html.meta([
    //   attribute.attribute("content", page.description),
    //   attribute.name("description"),
    // ]),
    // metatag("og:type", "website"),
    // metatag("og:image", preview_image),
    // metatag("og:title", page.meta_title),
    // metatag("og:description", page.description),
    // metatag("og:url", page_url),
    // metatag("twitter:card", "summary_large_image"),
    // metatag("twitter:url", ctx.hostname),
    // metatag("twitter:title", page.meta_title),
    // metatag("twitter:description", page.description),
    // metatag("twitter:image", preview_image),
    html.script(
      [
        attribute.src("https://plausible.io/js/plausible.js"),
        attribute.attribute("data-domain", "gleam.run"),
        attribute.attribute("defer", ""),
        attribute.attribute("async", ""),
      ],
      "",
    ),
    html.link([
      // attribute.href("/styles/main.css?v=" <> ctx.styles_hash),
      attribute.href("/styles/main.css"),
      attribute.rel("stylesheet"),
    ]),
    html.link([
      attribute.attribute("as", "image"),
      attribute.href("/images/lucy/lucyhappy.svg"),
      attribute.rel("preload"),
    ]),
  ]

  html.html([], [
    html.head([], head_elements),
    html.body([], page_content),
  ])
}
