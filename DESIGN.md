---
name: Extra Storage
description: "Tyki W. · Software Product & Data Science: a person at the centre, every facet on its own spoke."
colors:
  maroon-wall: "#873734"
  cloud-disc: "#ecf0f1"
  ink: "#1d1a1a"
  blush: "#f4e9e6"
  blush-soft: "#e8d3cf"
  warm-ash: "#5b5350"
typography:
  display:
    fontFamily: "Hanken Grotesk, -apple-system, BlinkMacSystemFont, Segoe UI, sans-serif"
    fontSize: "clamp(40px, 4.6vw, 64px)"
    fontWeight: 600
    lineHeight: 1
    letterSpacing: "-0.02em"
  body:
    fontFamily: "Hanken Grotesk, -apple-system, BlinkMacSystemFont, Segoe UI, sans-serif"
    fontSize: "clamp(17px, 1.6vw, 23px)"
    fontWeight: 500
  title:
    fontFamily: "Hanken Grotesk, -apple-system, BlinkMacSystemFont, Segoe UI, sans-serif"
    fontSize: "calc(var(--d) * 0.165)"
    fontWeight: 600
    lineHeight: 1.05
    letterSpacing: "-0.01em"
  label:
    fontFamily: "Hanken Grotesk, -apple-system, BlinkMacSystemFont, Segoe UI, sans-serif"
    fontSize: "max(11px, calc(var(--d) * 0.1))"
    fontWeight: 500
rounded:
  full: "50%"
spacing:
  disc-inset: "10px"
  row-gap: "20px"
  scatter-gap: "22px"
  stage-gap: "36px"
  spoke-min: "60px"
  page-y: "clamp(24px, 4vw, 56px)"
  page-x: "clamp(20px, 5vw, 72px)"
components:
  hub-title:
    textColor: "{colors.blush}"
    typography: "{typography.display}"
  hub-tagline:
    textColor: "{colors.blush-soft}"
    typography: "{typography.body}"
  hub-portrait:
    backgroundColor: "{colors.cloud-disc}"
    rounded: "{rounded.full}"
    size: "clamp(124px, 19vh, 170px)"
  hub-portrait-tag:
    backgroundColor: "{colors.maroon-wall}"
    textColor: "{colors.blush}"
    rounded: "{rounded.full}"
    padding: "4px 14px 5px"
  facet:
    backgroundColor: "{colors.cloud-disc}"
    textColor: "{colors.ink}"
    typography: "{typography.title}"
    rounded: "{rounded.full}"
    padding: "{spacing.disc-inset}"
    size: "clamp(110px, 14.6vh, 132px)"
  facet-small:
    size: "clamp(96px, 12.4vh, 112px)"
  facet-large:
    size: "clamp(128px, 17.5vh, 158px)"
  facet-lead:
    backgroundColor: "{colors.cloud-disc}"
    textColor: "{colors.ink}"
    rounded: "{rounded.full}"
  facet-note:
    textColor: "{colors.warm-ash}"
    typography: "{typography.label}"
  facet-burst:
    backgroundColor: "{colors.cloud-disc}"
    rounded: "{rounded.full}"
---

# Design System: Extra Storage

## Overview

**Creative North Star: "A Person, Not a Menu"**

Tyki sits at the centre of a flat maroon wall, and every facet of Tyki's life hangs off that portrait on its own spoke. The portrait itself is the way into the Bio. The facets are pale circles scattered evenly around the centre, so nothing clumps and nothing is ranked or grouped by category. The system refuses the portfolio pattern of a header over a card grid. Navigation is a constellation around a person.

The world is spare: one ground colour, one disc colour, one typeface in two weights, hairline spokes and faint dotted orbit rings that mean nothing beyond "orbit". Depth comes only from rings around circles. Motion is deliberate and episodic. It happens at arrival (the facets fly out from the portrait), on intent (a disc hops on hover or focus) and on departure (the clicked circle grows to fill the screen). Nothing moves while the visitor is just looking.

The system is built to grow. A new facet is one entry in `_data/facets.yml`. The scatter makes room for it around the portrait, and the system needs no new layout, label or category to take it.

**Key Characteristics:**
- Flat maroon wall (the binding brand ground), pale circular facets, near-black names.
- One grotesk (Hanken Grotesk 500/600). No serif, slab or script display type.
- Circles only: every interactive and identity shape is a perfect circle.
- Hub and spoke: the portrait (the Bio link) at the core, spokes to each facet, an evenly spaced, seeded scatter that looks the same on every visit.
- One monochrome icon per facet, in Near-Black Ink: brand marks for the outside profiles, simple line drawings for the rest.
- Episodic motion (entrance, hop, burst) and no ambient motion. Reduced motion removes all of it.
- Works without JavaScript: the facets fall back to a plain centred row of circles under the portrait.

## Colors

A single warm maroon ground carries pale circles and blush-toned type. The palette is two surfaces and the inks for each.

### Primary
- **Maroon Wall** (#873734): the whole page ground, edge to edge, on the home page. This is the site's original background and a binding brand commitment. It is never tinted, gradiented or swapped for another hue. Text selection inverts it: Cloud Disc background with Maroon Wall text.

### Neutral
- **Cloud Disc** (#ecf0f1): the one surface colour on the wall. It fills the facet discs, the portrait's backing and its 8px ring, the lead facet's outer ring, and the burst circle that floods the screen on click.
- **Near-Black Ink** (#1d1a1a): facet names on Cloud Disc (about 14.8:1).
- **Blush** (#f4e9e6): type set straight on the wall: the site title, and the keyboard focus outline (about 6.7:1 on the wall). The spokes and rings are Blush at reduced opacity: spokes at 50% (rgba(244, 233, 230, .5)), brightening to 95% when their facet is hovered or focused; orbit rings at 17% (rgba(244, 233, 230, .17)).
- **Soft Blush** (#e8d3cf): secondary type on the wall, the tagline (about 5.6:1).
- **Warm Ash** (#5b5350): the small note line inside a disc ("LinkedIn", "Backing nurses", the post count), and the outbound arrow, which inherits it.

### Named Rules
**The One Wall Rule.** The ground is Maroon Wall, flat, everywhere on the hub. Content sits on Cloud Disc circles or directly on the wall in Blush. There is no third surface.

**The Blush-Only-On-Maroon Rule.** Lines and type that sit directly on the wall are Blush or Soft Blush. Ink and Warm Ash appear only inside Cloud Disc.

## Typography

**Display Font:** Hanken Grotesk (with -apple-system, BlinkMacSystemFont, Segoe UI, sans-serif)
**Body Font:** Hanken Grotesk, same stack
**Weights loaded:** 500 and 600 only

**Character:** One clean, slightly warm grotesk carries everything. Hierarchy comes from size and the 500/600 weight step, never from a second family.

### Hierarchy
- **Display** (600, clamp(40px, 4.6vw, 64px), line-height 1, -0.02em): the site title "Extra Storage", top left (centred at 700px and below).
- **Body** (500, clamp(17px, 1.6vw, 23px)): the tagline under the title, "Tyki W. · Software Product & Data Science", in Soft Blush.
- **Title** (600, 0.165 × disc diameter, line-height 1.05, -0.01em, no wrap): the facet name inside each circle. It scales with the disc, so it runs from about 18px on a small disc to about 26px on a large one, and a long name shrinks further to fit (`min()` against the disc width divided by 0.6 × its character count).
- **Label** (500, 0.1 × disc diameter with an 11px floor, no wrap): the note line under a facet name, in Warm Ash, with the 11px outbound arrow on external facets.

### Named Rules
**The One Family Rule.** Hanken Grotesk at 500 and 600 is the only face in this world. No serif, slab, script or curvy display type. (Lobster was removed at Tyki's request, and the legacy Roboto Slab look is not part of this world.)

**The Type-Scales-With-Its-Circle Rule.** Text inside a disc is sized from the disc's diameter (`--d`), not from a fixed ramp, so a facet of any size keeps the same proportion of name to circle.

## Layout

The hub fills at least one viewport (100svh) as a two-row grid. The identity block (title and tagline) sits on top. The stage takes the rest, with page padding of clamp(24px, 4vw, 56px) top and bottom and clamp(20px, 5vw, 72px) at the sides.

**With JavaScript** the stage becomes a field. The portrait is pinned at the centre and the facets are absolutely positioned around it by `hub.js`:
- **Even spacing.** Facet *i* of *n* sits at an angle of start + *i* × 360°/*n*, nudged by up to about 14° either way. The start is -0.35 rad on wide screens (the first facet just above the right) and straight up on tall ones.
- **Seeded jitter.** The nudge and each radius (0.6 to 1.0 of the reach) come from a fixed-seed generator, so the scatter looks organic but is identical on every visit.
- **Tall screens.** A narrow screen has no room beside the portrait, so the vertical position is pushed outward (the square root of the sine) and radii stay between 0.8 and 1.0. Circles fill the space above and below the portrait instead of crowding its sides.
- **Elliptical reach.** The radii follow the stage's aspect ratio, capped at 620px horizontally and 360px vertically.
- **Relaxation.** 120 passes push circles apart until at least 22px of gap separates any two discs, keep at least 60px of visible spoke between the portrait ring and each disc, and clamp every disc (the lead facet's outer ring included) inside the stage.
- **Order is neighbourhood.** YAML order is the order around the portrait, so neighbours in the list sit side by side. Keep related facets apart in the list (Code and AI are not adjacent). There are no categories, groups or labels.

**Without JavaScript** the stage is a centred column: the portrait with its Bio tag, then a wrapping, centred row of circles with a 20px gap, and 36px between portrait and row.

**Sizes.** Portrait clamp(124px, 19vh, 170px). Facets come in three sizes: small clamp(96px, 12.4vh, 112px), medium clamp(110px, 14.6vh, 132px) (the default) and large clamp(128px, 17.5vh, 158px). At 700px and below, sizes follow the screen width: portrait clamp(96px, 28vw, 116px), facets clamp(76px, 20vw, 86px) / clamp(84px, 23vw, 94px) / clamp(92px, 26vw, 106px). Phone discs hold only the icon (0.24 × diameter) and the name; the note line is visually hidden but still read by screen readers. The tagline steps down to clamp(14px, 4.4vw, 17px), the stage has a 480px minimum height (380px above), and the identity block centres. On phones the stage sits 12px below the tagline. Everything must fit in one viewport from 1024 × 573 to 1920 wide, and on phones from 300 wide.

## Elevation & Depth

The world is flat. There are no drop shadows, no blur and no gradients. The only depth device is the **ring**: a zero-blur spread shadow that draws a concentric band around a circle. It reads as an orbit, not as lift.

### Shadow Vocabulary
- **Portrait ring** (`box-shadow: 0 0 0 8px #ecf0f1`): an 8px Cloud Disc band around the portrait. It marks the centre of the hub.
- **Lead ring** (`box-shadow: 0 0 0 5px #873734, 0 0 0 7px #ecf0f1`): a 5px Maroon gap, then a 2px Cloud Disc ring, on the one lead facet. It echoes the portrait ring to say "start here".

### Named Rules
**The Rings-Not-Shadows Rule.** Depth is a concentric ring with zero offset and zero blur. An offset or blurred shadow does not belong in this world.

**The One Lead Rule.** At most one facet carries `lead: true` and the second ring. Today that is WorkforceIQ, Tyki's company and the most important thing on the page; it is also the one large circle. Two leads would mean no lead.

## Shapes

Everything that matters is a perfect circle (50% radius): the portrait, every facet disc, its hit area, the focus outline's silhouette, the burst, and the orbit rings drawn in SVG. Spokes are straight 2px lines with round caps, running from the portrait's centre to each facet's centre. Orbit rings are 1.5px dotted circles (dash 2, gap 8) at 42%, 72% and 102% of the field's reach. There are no rectangles, cards or corner radii in the hub. The one non-circle is the portrait's Bio tag, a fully rounded pill.

## Components

### Portrait Hub
The person at the centre, and the link to the Bio (`/about/`).
- **Shape:** circle, clamp(124px, 19vh, 170px), image cropped to cover, on Cloud Disc with the 8px portrait ring.
- **Bio tag:** a pill on the bottom of the ring reading "Bio": Maroon Wall fill, a 2px Cloud Disc ring, Blush 600 at 15px. It pairs the wall and disc colours the way the lead ring does. The link's accessible name is "Bio: about Tyki W."; the image itself has empty alt text.
- **Behaviour:** it is the first tab stop. It hops on hover or focus like a facet (the face moves, the link stays still) and bursts on click like an internal facet. Focus outline offset 16px, to clear the ring.
- **Entrance:** scales up from 0.6 and fades in (0.7s on the overshoot spring, 0.4s fade). It arrives first.

### Facet
A pale circle that is the whole navigation item: an icon, a name and a short note, centred.
- **Shape and fill:** circle in Cloud Disc, 10px inner padding, icon, name and note stacked with a 4px gap.
- **Icon:** one monochrome icon in Near-Black Ink at 0.19 × disc diameter, chosen by `icon:` in YAML and drawn in `_includes/facet-icon.html`. Outside profiles use their brand marks (LinkedIn, GitHub, Hugging Face, from Simple Icons). WorkforceIQ uses its own brain logomark, taken from the source vector and stripped to bare shapes so it can take the ink colour: the dots in full ink, the W at 55% (echoing the logo's light W on dark dots), drawn slightly larger (0.32 × diameter wide; 0.38 on phones) because fine dots read lighter than solid marks. Featured uses a newspaper outline with a solid headline block. Facets with no brand use a simple 2px line drawing (Analytics: a histogram under a lighter bell curve, a nod to the Bayesian posts; a pulse line is also available). A secondary stroke inside an icon is drawn at about 50% ink, the same lighter tone as WorkforceIQ's W.
- **Name:** never wraps. A long name shrinks to fit its circle (`--chars`, the name's length, is set per facet).
- **Sizes:** small, medium (default) or large, set by `size: 1 | 2 | 3` in YAML.
- **Note:** a short phrase, or the live post count (`posts: true`). External destinations (any `https://` URL) open in a new tab (`target="_blank"`, `rel="noopener"`) and add an 11px outbound arrow and a visually hidden ", opens in a new tab".
- **Hit area vs. disc:** the link is the still, circular hit area. The disc inside it is what moves, so a pointer near the edge never loses hover mid-hop.
- **Hover / focus (scattered hub only):** the disc hops (0.5s: up 14px, down past rest by 2px, settle) and its spoke brightens from 50% to 95% Blush. Sibling discs dim to 82% opacity while one is hovered.
- **Focus-visible:** a 3px Blush outline, offset 5px (11px on the lead facet, to clear its ring).
- **Lead variant:** adds the lead ring. Only one facet may lead.

### Spokes and Orbit Rings
Thin SVG linework drawn by `hub.js` behind the circles.
- **Spokes:** 2px, round caps, Blush at 50%. On entrance each spoke draws outward from the portrait (stroke-dashoffset over 0.95s, ease-out), in step with its facet. During a resize the circles and spokes follow the window frame by frame with their transitions off, drawn from the same centre, so a spoke never comes loose from its circle.
- **Orbit rings:** three dotted circles, Blush at 17%, fading in over 1.2s after a 0.6s delay. They are decoration only and carry no meaning or labels.

### Entrance (signature)
Facets expand from the middle outward. Each facet starts at the centre at 25% scale and transparent, then flies to its spiral position at full scale over 0.95s on the **overshoot spring** (cubic-bezier(.34, 1.45, .5, 1)), staggered 90ms per facet after a 280ms lead-in. The overshoot is the "jump" Tyki asked for. It belongs to the entrance (portrait and facets) only.

### Burst (signature)
A click becomes a transition. On a plain left click the clicked facet's circle is cloned as a fixed Cloud Disc circle, which grows until it covers the furthest viewport corner (560ms, cubic-bezier(.7, 0, .25, 1)), then the browser navigates. Only internal links burst: external facets open in a new tab at once and the home page stays as it was. Modified clicks (cmd, ctrl, shift, alt or middle button) skip it too. A 900ms timeout navigates if the animation never reports back, and a page restored from the back/forward cache removes any leftover burst.

### Motion Rules
**The Overshoot-Is-For-Arrival Rule.** The spring easing cubic-bezier(.34, 1.45, .5, 1) is reserved for the entrance. Hops and spoke draws use the ease-out cubic-bezier(.16, 1, .3, 1), and the burst uses cubic-bezier(.7, 0, .25, 1). Do not spread the overshoot to other transitions.

**The No Ambient Motion Rule.** Nothing moves on its own after the entrance: no drift, float, pulse or rotation. Continuous ambient drift was tried and removed as noise. Motion answers arrival, intent and departure only.

**The Reduced-Motion-Is-Stillness Rule.** Under `prefers-reduced-motion: reduce` the entrance transitions, hop and burst are all removed. Facets appear in place and links navigate directly. Without JavaScript, there is no scatter and no motion, just the plain row.

## Do's and Don'ts

### Do:
- **Do** keep the ground flat Maroon Wall (#873734) on every hub surface.
- **Do** add a facet as one entry in `_data/facets.yml` (name, note or `posts`, url, icon, size 1/2/3), placed in the list away from related facets. Let the scatter place it.
- **Do** keep the scatter deterministic: fixed seed, even spacing with a small nudge, at least 22px between circles and at least 60px of visible spoke.
- **Do** give exactly one facet `lead: true` (today, WorkforceIQ) and the second ring with it.
- **Do** put movement on the inner disc and keep the link's circular hit area still.
- **Do** keep the no-JS fallback working: the portrait over a plain centred row of circles.
- **Do** keep the portrait as the Bio link, with its tag, so the Bio needs no circle of its own.
- **Do** honour reduced motion by removing the entrance, hop and burst entirely.

### Don't:
- **Don't** add categories, group headings or labels to the hub. Facets are scattered so related things don't clump.
- **Don't** show a facet that has nothing behind it.
- **Don't** introduce a second typeface or any serif, slab, script or curvy display type.
- **Don't** use offset or blurred shadows, gradients or textures. Depth is the zero-blur ring only.
- **Don't** use brand colours or filled tiles behind icons; brand marks are redrawn in ink. One monochrome icon per facet, plus the small outbound arrow on external facets, and nothing else.
- **Don't** add ambient or looping motion. The only movement is the entrance, the hover/focus hop and the click burst.
- **Don't** apply the overshoot spring outside the entrance.
- **Don't** give more than one facet the lead ring.
- **Don't** introduce rectangles, cards or corner radii into the hub. Every shape is a circle, apart from the portrait's Bio pill.

<!-- Known drift (not part of this system): inner pages (Bio, Analytics, All Posts, posts) still use the legacy look from `_sass/site.scss` and `_sass/variables.scss`: Roboto Slab and Alegreya Sans SC titles with soft text-shadows, PT Serif/PT Mono body. `_sass/variables.scss` @imports Bree Serif and Alegreya Sans SC from Google Fonts on every page, the hub included, although the hub uses neither. The click burst lands on those legacy pages. Bring them into this world in a later pass; do not copy them as precedent. -->
