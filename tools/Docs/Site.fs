namespace YAVSRG.CLI

open System.Text.RegularExpressions
open System.IO
open Percyqaz.Data.Markdown

module Site =

    module MarkdownToHtml =

        let rec private paragraph (p: MarkdownParagraph) =
            match p with
            | Heading(size, body, _) -> sprintf "<h%i>%s</h%i>" size (spans body) size
            | Paragraph(body, _) -> sprintf "<p>%s</p>" (spans body)
            | Span(body, _) -> spans body
            | ListBlock(_kind, items, _) ->
                let content =
                    items |> List.map(fun ps -> sprintf "<li>%s</li>" (paragraphs ps)) |> String.concat ""

                sprintf "<ul>%s</ul>" content
            | HorizontalRule(_char, _) -> "<hr/>"
            | CodeBlock(code, _, _, _language, _, _) -> sprintf "<pre><code>%s</code></pre>" code
            | QuotedBlock(ps, _) -> sprintf "<blockquote>%s</blockquote>" (paragraphs ps)
            | YamlFrontmatter _
            | TableBlock _
            | OutputBlock _
            | OtherBlock _
            | LatexBlock _
            | EmbedParagraphs _
            | InlineHtmlBlock _ -> ""

        and private paragraphs (ps: MarkdownParagraphs) =
            List.map paragraph ps |> String.concat ""

        and private spans (ss: MarkdownSpans) = List.map span ss |> String.concat ""

        and private span (s: MarkdownSpan) =
            match s with
            | Literal(text, _) -> text
            | InlineCode(code, _) -> sprintf "<code>%s</code>" code
            | Strong(body, _) -> sprintf "<strong>%s</strong>" (spans body)
            | Emphasis(body, _) -> sprintf "<em>%s</em>" (spans body)
            | DirectLink(body, link, _title, _) -> sprintf "<a href=\"%s\">%s</a>" link (spans body)
            | DirectImage(_body, link, title, _) ->
                sprintf "<img src=\"%s\" alt=\"%s\" />" link (Option.defaultValue "" title)
            | IndirectImage(_body, _link, _key, _) -> ""
            | IndirectLink(_body, _original, _key, _) -> ""
            | AnchorLink(_link, _) -> ""
            | HardLineBreak _ -> "<br/>"
            | EmbedSpans(_custom_spans, _) -> ""
            | LatexDisplayMath(_code, _) -> ""
            | LatexInlineMath(_code, _) -> ""

        let render_document (md: MarkdownDocument) = paragraphs md.Paragraphs

    //// WIKI GENERATOR

    type private WikiPage =
        {
            Title: string
            Html: string
            Filename: string
            SourcePath: string
        }

    type private Wiki =
        {
            SourcePath: string
            OutputPath: string
            CounterpartPath: string
            IsDeveloper: bool
        }

        member this.Label = if this.IsDeveloper then "Interlude Developer Wiki" else "Interlude Wiki"

    let private parse_wiki_file (path: string) =
        let text = File.ReadAllText(path).Replace("\r", "")
        let split = text.Split("---", 3, System.StringSplitOptions.TrimEntries)

        if split.Length <> 3 || split.[0] <> "" then
            failwithf "Problem with format of wiki file: %s" path

        let header_info =
            split.[1].Split("\n")
            |> Array.map(fun line ->
                let parts = line.Split(":", System.StringSplitOptions.TrimEntries) in (parts.[0], parts.[1])
            )
            |> Map.ofSeq

        if not(header_info.ContainsKey("title")) then
            failwithf "Page at '%s' is missing 'title'" path

        let html = split.[2] |> Markdown.Parse |> MarkdownToHtml.render_document

        {
            Title = header_info.["title"]
            Html = html
            Filename = Path.GetFileNameWithoutExtension(path)
            SourcePath = path
        }

    let private render_sidebar (pages: WikiPage array) (active_page: string) =
        let page_link (page: WikiPage) =
            let current = if page.Filename = active_page then " aria-current=\"page\"" else ""
            sprintf "<a class=\"wiki-sidebar-link\" href=\"%s\"%s>%s</a>" (page.Filename + ".html") current page.Title

        let index = pages |> Array.find(fun p -> p.Filename = "index")

        let links =
            pages |> Array.filter(fun p -> p.Filename <> "index") |> Array.map page_link |> String.concat "\n"

        sprintf
            "<a class=\"wiki-sidebar-link wiki-home-link\" href=\"index.html\"%s>%s</a>%s"
            (if active_page = "index" then " aria-current=\"page\"" else "")
            index.Title
            links

    let private rewrite_markdown_links (html: string) =
        Regex.Replace(
            html,
            "(?<prefix>href=\"[^\"]+)\\.md(?<suffix>(?:#[^\"]*)?\")",
            "${prefix}.html${suffix}",
            RegexOptions.IgnoreCase
        )

    let private generate_wiki (wiki: Wiki) =
        let source_files =
            Directory.EnumerateFiles(wiki.SourcePath)
            |> Seq.filter(_.EndsWith(".md", System.StringComparison.OrdinalIgnoreCase))
            |> Seq.map parse_wiki_file
            |> Array.ofSeq

        let pages =
            source_files |> Array.filter(fun p -> p.Filename <> "index") |> Array.sortBy(_.Title)

        let index_page = source_files |> Array.find(fun p -> p.Filename = "index")
        let all_pages = Array.append [| index_page |] pages
        let output_directory = Path.Combine(SITE_PATH, "files", wiki.OutputPath)
        Directory.CreateDirectory(output_directory) |> ignore

        let wiki_template =
            File.ReadAllText(Path.Combine(SITE_PATH, "templates", "wiki_template.html"))

        for page in all_pages do
            let edit_link =
                if page.SourcePath = "" then
                    ""
                else
                    let relative = Path.GetRelativePath(YAVSRG_PATH, page.SourcePath).Replace('\\', '/')
                    sprintf "https://github.com/YAVSRG/YAVSRG/edit/main/%s" relative

            let page_html =
                wiki_template
                    .Replace("{{title}}", sprintf "%s - %s" page.Title wiki.Label)
                    .Replace("{{wiki_label}}", wiki.Label)
                    .Replace("{{content}}", rewrite_markdown_links page.Html)
                    .Replace("{{sidebar}}", render_sidebar all_pages page.Filename)
                    .Replace("{{edit_link}}", edit_link)
                    .Replace("{{edit_visibility}}", (if edit_link = "" then " hidden" else ""))
                    .Replace("{{counterpart_label}}", { wiki with IsDeveloper = not wiki.IsDeveloper }.Label)
                    .Replace("{{counterpart_path}}", wiki.CounterpartPath)

            File.WriteAllText(Path.Combine(output_directory, page.Filename + ".html"), page_html)

    let private generate_index (version: string) : unit =
        let release_date =
            File.GetLastWriteTime(Path.Combine(LATEST_CHANGELOG_PATH)).ToUniversalTime().ToString("dd-MM-yyyy")

        let template =
            File.ReadAllText(Path.Combine(SITE_PATH, "templates", "index_template.html"))

        File.WriteAllText(
            Path.Combine(SITE_PATH, "files", "index.html"),
            template.Replace("{{latest_release}}", version).Replace("{{latest_release_date}}", release_date)
        )

    let private generate_tos_pp () : unit =
        let template =
            File.ReadAllText(Path.Combine(SITE_PATH, "templates", "page_template.html"))

        let build_page (file: string) (title: string) (content: string) =
            File.WriteAllText(file, template.Replace("{{title}}", title).Replace("{{content}}", content))

        Markdown.Parse(File.ReadAllText(Path.Combine(SITE_PATH, "templates", "terms_of_service.md")))
        |> MarkdownToHtml.render_document
        |> build_page (Path.Combine(SITE_PATH, "files", "terms_of_service.html")) "Terms of Service"

        Markdown.Parse(File.ReadAllText(Path.Combine(SITE_PATH, "templates", "privacy_policy.md")))
        |> MarkdownToHtml.render_document
        |> build_page (Path.Combine(SITE_PATH, "files", "privacy_policy.html")) "Privacy Policy"

    let private generate_changelog () : unit =
        let changelog_template =
            File.ReadAllText(Path.Combine(SITE_PATH, "templates", "changelog_template.html"))

        let re = Regex("(?=\s[0-9]\.[0-9]+\.[0-9]+.*\s*\=\=\=\=)")

        let content =
            File.ReadAllText(FULL_CHANGELOG_PATH)
            |> re.Split
            |> Array.map _.Trim()
            |> Array.except [ "" ]
            |> Array.map Markdown.Parse
            |> Array.map MarkdownToHtml.render_document
            |> Array.map(sprintf "<div class=\"frame text-2xl container flex flex-col mx-auto p-4\">%s</div>")
            |> String.concat ""

        File.WriteAllText(
            Path.Combine(SITE_PATH, "files", "interlude", "changelog.html"),
            changelog_template.Replace("{{title}}", "Changelog").Replace("{{content}}", content)
        )

    let private copy_site_assets () : unit =
        let src = Path.Combine(SITE_PATH, "templates")
        let dest = Path.Combine(SITE_PATH, "files")

        Directory.GetFiles(src)
        |> Seq.filter(fun path ->
            let name = Path.GetFileName(path) in not(name.EndsWith("_template.html")) && not(name.EndsWith(".md"))
        )
        |> Seq.iter(fun path -> File.Copy(path, path.Replace(src, dest), true))

    let generate_site () : unit =
        generate_wiki
            {
                SourcePath = WIKI_FILES_PATH
                OutputPath = Path.Combine("interlude", "wiki")
                CounterpartPath = "../developers/index.html"
                IsDeveloper = false
            }

        generate_wiki
            {
                SourcePath = DEVELOPER_WIKI_FILES_PATH
                OutputPath = Path.Combine("interlude", "developers")
                CounterpartPath = "../wiki/index.html"
                IsDeveloper = true
            }

        generate_tos_pp()
        generate_changelog()
        generate_index(Version.version())
        copy_site_assets()
