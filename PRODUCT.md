# Product

<!-- impeccable:product-schema 1 -->

## Platform

web

## Users

Primary: curious general readers who find Tyki W. by name or through a shared
link and want to know who Tyki is and what Tyki thinks about. They arrive on
phones and laptops, usually from LinkedIn, a search for the name, or a shared
post, and spend a few minutes deciding whether Tyki is worth following.

Secondary (served, not optimized for): healthcare and data peers, recruiters
and collaborators sizing Tyki up.

## Product Purpose

A personal site that is "a holding space for learning about Tyki": the place
Tyki controls their own narrative, now and as the work grows. Success means a
visitor leaves with a clear, accurate picture of who Tyki is and connects on
LinkedIn.

## Positioning

Broad on purpose: "Software Product & Data Science". It is about the person,
not a single niche. The current mission (championing the nursing profession
through healthcare workforce analytics) and interests (political economy,
moral philosophy, the dynamics of power, futsal) appear in the bio and writing
rather than the headline.

## Operating Context

- Jekyll on GitHub Pages (github-pages gem), published from `master` at
  https://tykiww.github.io. Must stay on Jekyll and GitHub Pages.
- Site name: "Extra Storage". Public name: "Tyki W." (never the full surname).
- Home is a facet hub (`_layouts/home.html`, facets listed in
  `_data/facets.yml`). Inner pages: Bio (`/about/`), Analytics (`/projects/`,
  cards of selected posts), All Posts (`/blog/`), 36 posts from 2017-2020 (R,
  Bayesian statistics, scraping, modeling), RSS feed. Inner pages still use the
  older look.
- Outbound profiles: LinkedIn (`tyki-w`, to confirm), GitHub (`tykiww`),
  Hugging Face (`tykiww`).

## Capabilities and Constraints

- No email address on the site.
- No "newsroom" or press page (Tyki finds it pretentious). A plain Featured
  list (`/featured/`, from `_data/featured.yml`) of articles, videos and
  research is fine: one Poets&Quants piece, not every mention.
- No analytics currently (Google Analytics was removed on purpose).
- New posts "in my lane" are planned; until then the 2017-2020 posts are the
  body of writing.
- Undecided: newsletter, custom domain, how future facets are organized.

## Brand Commitments

- "Extra Storage" as the site name; "Tyki W." as the byline.
- No curvy or script display type (Lobster was removed at Tyki's request).
- Binding: keep the original red/maroon background (#873734); clean and
  modular, not noisy.
- Binding: the home page is a hub and spoke of facets: circles that fly out
  from the portrait, each on its own spoke, scattered so related things are
  not clumped together. No categories and no group labels.
- Binding: show only facets that have something behind them. Today: Career
  (LinkedIn), AI (Hugging Face), Analytics, WorkforceIQ (workforce-iq.com),
  Featured (articles, videos, research) and Code (GitHub), with Code at the
  top on wide screens. The portrait at the centre is the Bio link. A new facet is
  one more entry in `_data/facets.yml`.
- Each facet carries a relevant icon: brand marks for outside profiles,
  simple line icons otherwise.
- Binding interaction: circles expand from the middle outward on load, jump on
  hover, and on click the circle grows to fill the screen before going to its
  destination.

## Evidence on Hand

- Bio text: `about/index.md`.
- Headshot: `assets/img/headshot.png`; Goblin Valley illustration (hotlinked
  from the Images repo).
- 36 posts in `_posts/` with images.
- No testimonials, press, talks, or client logos: do not fabricate any.

## Product Principles

1. Tyki controls the narrative: say only what Tyki has said or approved.
2. A person first, not a résumé: curiosity and personality over credentials.
3. One clear next step: connect on LinkedIn.
4. Quietly confident: substance without self-promotion (no press pages,
   no inflated claims).
5. Built to grow: new facets and writing slot in without redesigning again.
