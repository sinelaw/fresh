---
title: "What's New in Fresh (0.5.13)"
date: 2026-12-23
description: "Right-to-left text, code blocks drawn as pictures in Markdown and Typst compose, experimental HTML/PDF export, etc."
outline: false
---

# What's New in Fresh (0.5.13)

## Personal Thoughts

I hereby stand up on my hind feet and reject with both front hands the idea that human creativity is dying due to AI.

Our creativity as software engineers no longer focuses on individual lines of code, or indeed the task of detailed coding at all. Instead we're working on a higher level - more like team leads of yesteryear - data flow, high level structure. Occasionally we identify that some part of the system requires a performance-optimized algorithm, or more likely, that it doesn't and the complexity can be thrown out the window. But programming is not really a "writing" exercise anymore.

There's still plenty to do - the pace has increased and the workload is as high as it ever was - and us developers distinguish ourselves by the choices and ideas we introduce. Two highly skilled engineers can end up choosing completely different approaches to the same problem. Coding agents - more appropriately called engineering agents now - yield vastly different results when wielded by different people.

In this (brave? frightening? crazy?) new world, our own voices are important - more important than ever! I believe the value of individual expression will only increase as the world gets flooded with automatically generated content. So make your content.

What has this got to do with Fresh?

Fresh is a text editor and we still NEED you to write text. With your own bare hands. We NEED people to communicate with each other in their own voices. AI generated content is not direct communication - it's just a way of being productive. Productivity is important (and crucial to our society). But it isn't communication. Use Fresh to write text!

I'm focusing on improving the text-editing features of Fresh - free, natural language text. Code editing is still supported (and many people still use it!) and I'm not dropping the ball on that. But I'm trying to make Fresh better for natural-language, non-code text. See the features list below:

## Right-to-Left Text

See [Right-to-Left Text](/features/right-to-left).

Fresh has supported many "locales" (UI languages) since early on, but they were all left-to-right. Now, Fresh also has support for right-to-left text - עברית and عربي. The basic feature is that you can type RTL text naturally and it shows on screen, but also the UI itself can be switched to Hebrew or Arabic (use "Select Locale"). Use the command "Bidi: Cycle Paragraph Direction" to set the direction of the document's flow if the automatic logic gets it wrong.

<div class="showcase-demo">
  <img src="./rtl-text.png" alt="A document in Hebrew, Arabic and English" />
</div>

<div class="showcase-demo">
  <img src="./rtl-ui.png" alt="The same document with the interface in Hebrew, mirrored right to left" />
</div>

## Pictures in Preview (Compose) Mode

Graphics-in-the-terminal support has been improved to allow embedding pictures in the markdown (or typst) Preview Mode (aka Compose Mode). You still need a compatible terminal to see graphics: one with kitty-graphics support or sixel support (like xterm with some flags). Other terminals will just see blocky weird "pictures".

You can also define custom renderers attached to code blocks, open Settings and under the "markdown compose" plugin settings you'll find "renderer languages". A renderer is a program that takes the code block contents and produces an image. See the built-in default config for ideas.

<div class="showcase-demo">
  <img src="./pictures.png" alt="A tune in ABC notation with its engraved score under it, and a typeset formula" />
</div>

## Export to HTML or PDF (Experimental)

I'd like to encourage you to PRINT YOUR CONTENT and share physical copies of it! It will survive longer. It looks better. You can give it to someone! Anyway, Fresh now supports exporting documents to PDF (or HTML). The preview feature requires a graphics-supporting terminal (see above). 

See [Exporting](/features/markdown#exporting).

<div class="showcase-demo">
  <img src="./export.png" alt="The Export dialog, with a live preview of the page" />
</div>

## Workboard (Kanban) Plugin - Built-in

For managing your own rich life Fresh now comes with a "workboard" feature. Use it via the "Workboard: Open" command. There are two workboards: one for your orchestrator sessions, and another for your own custom tasks and notes. Use the keyboard arrows to move around and shift+arrow to move the cards. Or drag them around with the mouse. It's supposed to have a basic Trello-style experience (but very basic, for now).

<div class="showcase-demo">
  <img src="./workboard.png" alt="The Workboard's Tasks board, with cards in To do, Doing and Done" />
</div>

## Many weird plugins

Check out the "Package: Packages" (yes I know) command to explore a bunch of weird plugins I generated. There is a spell checker. I used it for this blog.

<div class="showcase-demo">
  <img src="./packages.png" alt="The package browser listing plugins, themes and languages" />
</div>

## Towards a Modern Web client for Fresh (Experimental)

Fresh has had a 'web' feature for a while now but I never published it or wrote about it. It provides a web-based, modern look and feel UI for the same functionality you get in the terminal. It's a bit like VSCode (but with Fresh's many different design choices). Why do we need it? Why did I build it? Where is it going? I don't know! Fresh is not VC backed and has no "business roadmap". But sometimes I tire of the bleakness of the terminal and feel a desire for a visual experience that is less eternally monospaced.

I made a big effort to re-architect parts of Fresh to make the terminal UI part a client that can be decoupled from a shared backend. The backend turns out to be this: an efficient API for workspaces and for loading and editing possibly huge documents over possibly remote workspaces. The web client is now just another client, like the terminal, but it's a fat client not a simple mirror of the terminal itself.

You can try it by building fresh with `--features web` and then running it with `--web`. This is all very experimental.

## Related

- [Full changelog](https://github.com/sinelaw/fresh/blob/master/CHANGELOG.md)
- [All features](/features/)
- [Getting started](/getting-started/)
