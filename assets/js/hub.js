// Home page facet hub: scatters the facets around the portrait, draws the
// spokes and orbit rings, runs the entrance, and grows a clicked facet to fill
// the screen before following its link. Without this script the facets stay
// a plain row of links.
(function () {
  'use strict';

  var stage = document.querySelector('[data-hub]');
  if (!stage) return;

  var svgNS = 'http://www.w3.org/2000/svg';
  var lines = stage.querySelector('.hub-lines');
  var core = stage.querySelector('.hub-core');
  var facets = Array.prototype.slice.call(stage.querySelectorAll('.facet'));
  var reduceMotion = window.matchMedia('(prefers-reduced-motion: reduce)');
  var GAP = 22;   // least space between two circles
  var SPOKE = 60; // least visible spoke between the portrait and a circle

  // Small seeded generator, so the scatter looks random but is the same on
  // every visit.
  function seeded(seed) {
    return function () {
      seed |= 0; seed = seed + 0x6D2B79F5 | 0;
      var t = Math.imul(seed ^ seed >>> 15, 1 | seed);
      t = t + Math.imul(t ^ t >>> 7, 61 | t) ^ t;
      return ((t ^ t >>> 14) >>> 0) / 4294967296;
    };
  }

  function place() {
    var w = stage.clientWidth;
    var h = stage.clientHeight;
    var coreR = core.offsetWidth / 2 + 8;
    var rand = seeded(20190505);
    var nodes = facets.map(function (li, i) {
      // the lead facet's outer ring reaches 7px past its disc
      var r = li.offsetWidth / 2 + (li.classList.contains('facet--lead') ? 7 : 0);
      return { li: li, r: r, i: i };
    });
    var maxR = nodes.reduce(function (m, n) { return Math.max(m, n.r); }, 0);
    var rx = Math.min(Math.max(w / 2 - maxR - 8, coreR + maxR), 620);
    var ry = Math.min(Math.max(h / 2 - maxR - 8, coreR + maxR), 360);
    // evenly spaced around the portrait, nudged by up to ~14 degrees and set
    // at uneven distances so it reads as scattered; the first facet sits just
    // above the right on wide screens and at the top on tall ones
    var tall = h > w;
    var step = Math.PI * 2 / nodes.length;
    var start = tall ? -Math.PI / 2 : -0.35;

    nodes.forEach(function (n) {
      var a = start + n.i * step + (rand() - 0.5) * 0.5;
      var t = 0.6 + 0.4 * rand();
      var sin = Math.sin(a);
      // a narrow screen has no room beside the portrait, so push circles up
      // and down into the free space above and below it
      if (tall) {
        sin = (sin < 0 ? -1 : 1) * Math.sqrt(Math.abs(sin));
        t = 0.8 + 0.2 * t;
      }
      n.x = Math.cos(a) * rx * t;
      n.y = sin * ry * t;
    });

    // Relax: push apart anything overlapping, keep clear of the portrait,
    // and stay inside the stage.
    for (var k = 0; k < 120; k++) {
      for (var i = 0; i < nodes.length; i++) {
        var p = nodes[i];
        for (var j = i + 1; j < nodes.length; j++) {
          var q = nodes[j];
          var dx = q.x - p.x, dy = q.y - p.y;
          var d = Math.sqrt(dx * dx + dy * dy) || 0.01;
          var min = p.r + q.r + GAP;
          if (d < min) {
            var push = (min - d) / 2;
            p.x -= dx / d * push; p.y -= dy / d * push;
            q.x += dx / d * push; q.y += dy / d * push;
          }
        }
        var dc = Math.sqrt(p.x * p.x + p.y * p.y) || 0.01;
        var minC = p.r + coreR + SPOKE;
        if (dc < minC) {
          p.x *= minC / dc; p.y *= minC / dc;
        }
        var limX = w / 2 - p.r - 4, limY = h / 2 - p.r - 4;
        p.x = Math.max(-limX, Math.min(limX, p.x));
        p.y = Math.max(-limY, Math.min(limY, p.y));
      }
    }

    nodes.forEach(function (n) {
      n.li.style.setProperty('--x', n.x.toFixed(1) + 'px');
      n.li.style.setProperty('--y', n.y.toFixed(1) + 'px');
    });

    draw(nodes, Math.max(rx, ry));
  }

  // The spokes and rings are drawn around the stage's centre, in the same
  // frame the circles are placed in, so a resize can never pull them apart.
  // They are made once and moved on every placement.
  var RINGS = [0.42, 0.72, 1.02];
  var rings = [], spokes = [];

  function draw(nodes, reach) {
    if (!rings.length) {
      RINGS.forEach(function () {
        var ring = document.createElementNS(svgNS, 'circle');
        ring.setAttribute('class', 'hub-ring');
        lines.appendChild(ring);
        rings.push(ring);
      });
      nodes.forEach(function (n) {
        var line = document.createElementNS(svgNS, 'line');
        line.setAttribute('class', 'hub-spoke');
        line.setAttribute('x1', 0);
        line.setAttribute('y1', 0);
        line.style.setProperty('--i', n.i);
        n.li.hubLine = line;
        lines.appendChild(line);
        spokes.push(line);
      });
    }

    rings.forEach(function (ring, k) {
      ring.setAttribute('r', (reach * RINGS[k]).toFixed(1));
    });

    nodes.forEach(function (n) {
      var line = spokes[n.i];
      var len = Math.sqrt(n.x * n.x + n.y * n.y).toFixed(1);
      line.setAttribute('x2', n.x.toFixed(1));
      line.setAttribute('y2', n.y.toFixed(1));
      // one dash the length of the spoke, drawn in by the entrance
      line.style.strokeDasharray = len;
      line.style.strokeDashoffset = len;
    });
  }

  // Grow the clicked circle until it covers the screen, then go. Links that
  // open in a new tab skip it and open straight away: the home page stays put.
  function burst(event) {
    var a = event.currentTarget;
    if (a.target === '_blank') return;
    if (event.defaultPrevented || event.button !== 0 ||
        event.metaKey || event.ctrlKey || event.shiftKey || event.altKey) return;
    if (reduceMotion.matches || !Element.prototype.animate) return;
    event.preventDefault();

    var box = a.getBoundingClientRect();
    var cx = box.left + box.width / 2;
    var cy = box.top + box.height / 2;
    var far = Math.max(
      Math.hypot(cx, cy), Math.hypot(window.innerWidth - cx, cy),
      Math.hypot(cx, window.innerHeight - cy),
      Math.hypot(window.innerWidth - cx, window.innerHeight - cy));
    var scale = (far * 2) / box.width + 0.2;

    var el = document.createElement('div');
    el.className = 'facet-burst';
    el.style.left = box.left + 'px';
    el.style.top = box.top + 'px';
    el.style.width = box.width + 'px';
    el.style.height = box.height + 'px';
    document.body.appendChild(el);

    var href = a.href;
    var go = function () { window.location.href = href; };
    var anim = el.animate(
      [{ transform: 'scale(1)' }, { transform: 'scale(' + scale.toFixed(2) + ')' }],
      { duration: 560, easing: 'cubic-bezier(.7, 0, .25, 1)', fill: 'forwards' });
    anim.onfinish = go;
    setTimeout(go, 900); // in case the animation never reports back
  }

  function wire() {
    core.addEventListener('click', burst);
    facets.forEach(function (li) {
      var a = li.querySelector('a');
      a.addEventListener('click', burst);
      var hot = function (on) {
        if (li.hubLine) li.hubLine.classList.toggle('is-hot', on);
      };
      a.addEventListener('mouseenter', function () { hot(true); });
      a.addEventListener('mouseleave', function () { hot(false); });
      a.addEventListener('focus', function () { hot(true); });
      a.addEventListener('blur', function () { hot(false); });
    });
  }

  // Coming back with the browser's back button can restore the page with the
  // burst still covering it; clear it.
  window.addEventListener('pageshow', function (e) {
    if (!e.persisted) return;
    Array.prototype.forEach.call(document.querySelectorAll('.facet-burst'), function (el) {
      el.remove();
    });
  });

  stage.classList.add('is-scattered');
  place();
  wire();
  // let the browser paint the start state before the entrance runs
  requestAnimationFrame(function () {
    requestAnimationFrame(function () { stage.classList.add('is-in'); });
  });

  // Follow a resize frame by frame. While it lasts the circles and spokes
  // move without their transitions, so nothing trails behind.
  var frame = 0, settle = 0;
  window.addEventListener('resize', function () {
    stage.classList.add('is-resizing');
    clearTimeout(settle);
    settle = setTimeout(function () { stage.classList.remove('is-resizing'); }, 250);
    if (!frame) {
      frame = requestAnimationFrame(function () { frame = 0; place(); });
    }
  });
})();
