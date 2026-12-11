---
title: A new Neovim live markdown previewer, but this time it's really live.
date: 2026-11-05
description: ""
tags: nvim
---

When picking a markdown previewer, there are two things worth considering: the **liveness** and the **fidelity**. Liveness mesaures how responsive the preview is, while the fidelity measures how close the preview is to the rendered markdown. You can compile a markdown once in a while and check the result on a browser, that approch has a high fidelity but low liveness. Or you canuse a WYSIWYG editor like Typora, which gives you both high liveness and fidelty.

I want to use a markdown previewer that has both high liveness and fidelity, at the same time, I want to use Neovim as my main editor. After a not so quick survey, I found the following options worth considering today:


- [iamcco/markdown-preview.nvim](https://github.com/iamcco/markdown-preview.nvim) The most popular markdown previewer. It renders directly to html and synchronize the scroll to the Neovim cursor position. High fidelity, high liveness. But I wish to see the cursor as well.
- [MeanderingProgrammer/render-markdown.nvim](https://github.com/MeanderingProgrammer/render-markdown.nvim) uses Neovim's conceal feature to simulate the final result. This gives a lightweight, near-WYSIWYG experience while keeping the full power of your editor. Works well if you don't have a lot of images or math equations. Personally I find coneal makes navigation in Nvim harder. Also sometimes you just want to look at the real thing.
- [yusukebe/gh-markdown-preview](https://github.com/yusukebe/gh-markdown-preview): Represents a class of standalone previewers. It supports live preview in the sense that you don't need to reload the browser manually. But it doesn't reflect the editing state in nvim.

There are a lot of live-previewers people use with Neovim, non of them have the level of synchronization I was looking for. If you plot some of these previewers on a coordinate with liveness and fidelity, you get something like the following:

<img src="../../../images/df8dsa.png">

Typora is the ideal, but it's hard to find a similar experience with Neovim. Most preivewers have high fidelity, but the editing part and the previewing part always don't feel live enough. Conceal based plugins are highly responsive, but they don't render the final result. This leaves a gap in the ecosystem. Where is the plugin that renders to a browser while synchronize not only the scroll, but also the cursor position in realtime?

[iamcco/markdown-preview.nvim](https://github.com/iamcco/markdown-preview.nvim) already has the setup for bidirectional connection between the browser and nvim, the design is as the following:

```mermaid
flowchart LR
    vim <-- "stdio JSON" --> rpc["node-rpc"]
    rpc <-- "IPC msgpack" --> client
```

We can take a step further to synchronize the

I tried to fill the gap by making a new one: [ailrk/live-preview.nvim](https://ailrk.github.io/live-preview.nvim/).


```mermaid
flowchart LR
    Nvim <-- "nvim api" --> server["livepreview.nvim"]
    server <-- "websocket" --> browser
```


