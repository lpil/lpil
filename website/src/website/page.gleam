import gleam/int
import gleam/list
import gleam/string
import gleam/time/calendar
import gleam/time/timestamp
import lustre/attribute
import lustre/element
import lustre/element/html
import website/ui

pub fn home() -> element.Element(a) {
  let now = timestamp.system_time()
  let #(date, time) = timestamp.to_calendar(now, calendar.utc_offset)
  let three_letters = fn(text) {
    calendar.month_to_string(date.month)
    |> string.to_graphemes
    |> list.take(3)
    |> string.concat
    |> string.pad_start(3, " ")
  }
  let weekday =
    calendar.day_of_week(date)
    |> calendar.day_of_week_to_string
    |> three_letters
  let month = calendar.month_to_string(date.month) |> three_letters
  let day = date.day |> int.to_string |> string.pad_start(2, "0")
  let hour = time.hours |> int.to_string |> string.pad_start(2, "0")
  let minute = time.minutes |> int.to_string |> string.pad_start(2, "0")
  let date =
    weekday <> " " <> day <> " " <> month <> " " <> hour <> ":" <> minute

  let ceefax = "https://en.wikipedia.org/wiki/Ceefax"
  let content =
    html.div([attribute.id("app")], [
      html.p([], [html.text("P100 CEEFAX 1 100       " <> date)]),

      html.header([], [
        html.h2([], [
          html.b([], [
            html.span([], [html.text("   Louis")]),
            html.text(" Pilfold"),
          ]),
        ]),
      ]),

      html.h2([], [
        html.b([], [html.text("Open sourcerer, acrobat, foghlaimeoir")]),
      ]),
      html.p([], [html.text("Living well in lovely old London")]),

      html.hr([]),

      html.h2([], [html.text("Blog posts and ramblings")]),
      html.ol([], [
        html.li([], [
          html.a([attribute.href("todo")], [
            html.text("Studying Gaeilge with Anki"),
          ]),
          html.time([attribute.datetime("")], [html.text("04 Feb, 2026")]),
        ]),
        html.li([], [
          html.a([attribute.href("todo")], [
            html.text("What I use, 2024 edition"),
          ]),
          html.time([attribute.datetime("")], [html.text("28 Dec, 2024")]),
        ]),
        html.li([], [
          html.a([attribute.href("todo")], [
            html.text("How to add metaprogramming to Gleam"),
          ]),
          html.time([attribute.datetime("")], [html.text("26 Dec, 2024")]),
        ]),
        html.li([], [
          html.a([attribute.href("todo")], [
            html.text("What I use, 2023 edition"),
          ]),
          html.time([attribute.datetime("")], [html.text("26 Dec, 2023")]),
        ]),
        html.li([], [
          html.a([attribute.href("todo")], [
            html.text("Using Gleam JS with Elixir's Phoenix"),
          ]),
          html.time([attribute.datetime("")], [html.text("11 Jan, 2023")]),
        ]),
        html.li([], [
          html.a([attribute.href("todo")], [
            html.text("Deploying Gleam on Fly.io"),
          ]),
          html.time([attribute.datetime("")], [html.text("19 Jun, 2022")]),
        ]),
        html.li([], [
          html.a([attribute.href("todo")], [
            html.text("Hello, Gleam!"),
          ]),
          html.time([attribute.datetime("")], [html.text("15 Apr, 2019")]),
        ]),
        html.li([], [
          html.a([attribute.href("todo")], [
            html.text("How to make a programming language"),
          ]),
          html.time([attribute.datetime("")], [html.text("11 Feb, 2017")]),
        ]),
        html.li([], [
          html.a([attribute.href("todo")], [
            html.text("Nesting is a CSS anti-pattern"),
          ]),
          html.time([attribute.datetime("")], [html.text("16 Oct, 2016")]),
        ]),
        html.li([], [
          html.a([attribute.href("todo")], [
            html.text("i3wm: Opening applications in the scratchpad "),
          ]),
          html.time([attribute.datetime("")], [html.text("25 Aug, 2014")]),
        ]),
      ]),

      html.hr([]),

      html.p([], [
        html.text(
          "Don't forget: computers can make you stupid and money can make you callous. Don't let them erode you.",
        ),
      ]),

      html.br([]),
      html.footer([], [
        html.p([], [
          html.a([attribute.href(ceefax)], [html.text("Ceefax")]),
          html.text(": the world at your fingertips"),
        ]),
      ]),
    ])

  ui.base_layout([content])
}
