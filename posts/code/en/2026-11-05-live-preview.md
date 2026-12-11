---
title: A new Neovim live markdown previewer, but this time it's really live.
date: 2026-11-05
description: ""
tags: nvim
---

When picking a markdown previewer, there are two things worth considering: the **liveness** and the **fidelity**. Liveness mesaures how responsive the preview is, while the fidelity measures how close the preview is to the rendered markdow. You can compile a markdown once in a while and check the result on a browser-an approch gives high fidelity but low liveness, or you can use markdown conceal which is literally part of the editor but it's far from the rendered result. You can also use a WYSIWYG editor like Typora, which gives you high liveness and fidelty at the same time.

I want Typora like experience but still using Neovim. After a not so quick survey I found that the live preview ecosystem can be largely represented by the following 3 projects:

- [iamcco/markdown-preview.nvim](https://github.com/iamcco/markdown-preview.nvim) The most popular markdown previewer. It renders directly to html and synchronize the scroll to the Neovim cursor position. High fidelity, high liveness. But I wish to see the cursor as well.
- [MeanderingProgrammer/render-markdown.nvim](https://github.com/MeanderingProgrammer/render-markdown.nvim) uses Neovim's conceal feature to simulate the final result. This gives a lightweight, near-WYSIWYG experience while keeping the full power of your editor. Works well if you don't have a lot of images or math equations. Personally I find coneal makes navigation in Nvim harder. Also sometimes you just want to look at the real thing.
- [yusukebe/gh-markdown-preview](https://github.com/yusukebe/gh-markdown-preview): Represents a class of standalone previewers. It supports live preview in the sense that you don't need to reload the browser manually. But it doesn't reflect the editing state in nvim.

If you plot some of these previewers on a coordinate with liveness and fidelity, you get something like the following:

<img src="../../../images/df8dsa.png">

Most preivewers have high fidelity, but the editing part and the previewing part always feel segregated. Conceal based plugins are highly responsive, but they don't render the final result. This leaves a gap in the ecosystem. Is there a plugin that renders to a browser while synchronize not only the scroll, but also the cursor position in realtime?

Yes there is! It's [ailrk/live-preview.nvim](https://ailrk.github.io/live-preview.nvim/)! A new markdown live preview plugin that supports **bidirectional cursor synchronization**. Besides filling a gap in the ecosystem, it also handles very large files smoothly.

<img src="../../../images/udofvz.gif">

Enough sales pitch. I want to talk about how it works.

## Live connection

[iamcco/markdown-preview.nvim](https://github.com/iamcco/markdown-preview.nvim) already has the right setup for bidirectional connection between the browser and nvim. It uses a node server as a proxy, on one end it talks to nvim with a stdio based rpc, on the other it creates a bidirectional connection to the browser.

```mermaid
flowchart LR
    vim["Vim / Neovim"] <-->|"RPC (msgpack / JSON)"| node["Node Server"]
    node -->|"WebSocket"| browser["Browser"]
```

The problem is that it requires an extra nodejs dependency. `iamcco/markdown` was made built in the early days of Neovim, where libuv api was not exposed to nvim yet.

```mermaid
flowchart LR
    Nvim <-- "nvim api" --> server["livepreview.nvim"]
    server <-- "WebSocket" --> browser
```

## Cursor Synchronization


## Large File Support


## Following the Buffer
