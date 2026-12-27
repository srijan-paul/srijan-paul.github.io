---
template: work
---

# Work

This is a publicly available record of my work with some personal commentary and highlights.

Day jobs notwithstanding, I've studied and built numerous things on the side—systems programming, FP, games, compilers, blah blah—
and some of these you can find on [my blog](/blog).

This page only includes projects and companies that I've worked on *professionally*.
i.e, no FOSS work and personal projects.

<div class="workplaceHeader">
  <div class="workplaceHeader-left">
    <div class="workplaceHeader-logo">
      <img
        src="/assets/work/pre6-logo.svg" width="42" height="42"
        alt="Pre6 logo"
      />
    </div>
  </div>

  <div class="workplaceHeader-right">
    <h2>Pre6</h2>
    <div class="workplaceHeader-designation">
        Early Engineer, a bit of everything
    </div>
    <em class="workplaceHeader-duration">
        May 2025 - Present 
    </em>
  </div>
</div>

Pre6 is a Manufacturing AI startup.
We build AI models and systems that understand engineering design.
These make factories use fewer resources, run faster, and have better quality control.

I joined as the fourth addition to our team, then designed and built our first public product: [lens](https://pre6.ai/lens).
I now work on the design and architecture of the broader Pre6 Platform.

This involves: **Product design, Machine Learning, Computational Geometry, Training+Inference,
and general systems design**.

Manufacturing is vast, so I'll leave out any industry-specific jargon.
Broadly, I've worked (so far) on:

- **AI Models**: Designed, trained, and served home-grown models from scratch.
  These beat prior state-of-the-art on processing engineering designs by a significant margin.
- **Manufacturing**: Visited factories to prototype and integrate our platform with existing manufacturing systems. 
- **Product**: Built and shipped Lens (a quality control system) and the pre6 app.
- **Market**: Onboarded our first few (non-beta) customers, before our sales pipeline was defined.

<div class="workplaceHeader">
  <div class="workplaceHeader-left">
    <div class="workplaceHeader-logo">
      <img 
        src="/assets/work/deepsource-logo.svg" width="42" height="42"
        alt="DeepSource logo"
      />
    </div>
  </div>

  <div class="workplaceHeader-right">
    <h2>DeepSource</h2>
    <div class="workplaceHeader-designation">
        Language Engineer
    </div>
    <em class="workplaceHeader-duration">
      October 2021 – January 2025 
    </em>
  </div>
</div>

A YC backed code health monitoring platform.
During my time here, I've worked across the board on several projects.
It's hard to summarize all the work in a few bullet points.
Even still, here's what I consider to be my most impactful work:

- [JavaScript Static Analyzer](https://app.deepsource.com/directory/analyzers/javascript): Fast and efficient static analysis built from the ground up.
  The analyzer is much more capable than existing linters like ESLint,
  and supports React, VueJS, Angular, Node, TypeScript, and JSX out of the box with zero configuration.
- **Security coverage**: Implemented a data-flow analysis engine to perform taint analysis on JavaScript projects.
  A basic architecture is [described on the blog](https://deepsource.com/blog/scanning-javascript-code-for-security-vulnerabilities).
- [IDE integration](https://deepsource.com/platform/ide): Built and maintained the plugin, along with its relevant services.
- Wrote web-services for collecting metrics, tracing, and connecting user's machines to our cloud.
- Built [AI AutoFix](https://deepsource.com/ai): A tree-sitter based product that can generate fixes for issues reported by DeepSource.
- **Software Component Analysis**: Built a language agnostic framework that finds vulnerable dependencies,
  and performs reachability analysis to only report the ones that actually
  affect the user's codebase.

<div class="workplaceHeader">
  <div class="workplaceHeader-left">
    <div class="workplaceHeader-logo">
      <img 
        src="/assets/work/tezos-logo.svg" width="42" height="42"
        alt="Tezos logo"
      />
    </div>
  </div>

  <div class="workplaceHeader-right">
    <h2>Tezos</h2>
    <div class="workplaceHeader-designation">
      Student Developer (Tezos Fellowship) 
    </div>
    <em class="workplaceHeader-duration">
      August 2021 – October 2021 
    </em>
  </div>
</div>

Tezos is a well-known blockchain network (perhaps not *that* well-known if I have to spell it out).
Work involved formal verification, smart contracts, programming language runtimes,
and web services.

- Using Haskell, I prototyped a formal verification tool for [Michelson](https://www.michelson.org/) – 
the bytecode format for Tezos.
- Implemented a genetic algorithm to breed and procedurally generate 
  digital pets with their custom avatars and varying attributes.
- Worked on a React based web client to interact with NFTs generated using
  the aforementioned genetic algorithm.

<div class="workplaceHeader">
  <div class="workplaceHeader-left">
    <div class="workplaceHeader-logo">
      <img 
        src="/assets/work/lablua-logo.png" width="42" height="42"
        alt="LabLua logo"
      />
    </div>
  </div>

  <div class="workplaceHeader-right">
    <h2>Google Summer of Code</h2>
    <div class="workplaceHeader-designation">
      Student Developer @ LabLua
    </div>
    <em class="workplaceHeader-duration">
      May 2021 – August 2021 
    </em>
  </div>
</div>



A Brazilian research lab that works on the Lua
programming language and its ecosystem.
This was my first time working on a production compiler,
and I'm still happy that I was able to get my foot out the door
by working on the [Pallene compiler](https://github.com/pallene-lang/pallene).

- Implemented Higher Order Functions in the Pallene compiler using lambda lifting.
- Added Closures and lexical capturing to the runtime.
- Implemented on IR-level compiler optimizatons.
- Improved error messages and diagnostics.

