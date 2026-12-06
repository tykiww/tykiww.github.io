---
layout: page
title: Featured
excerpt: "Articles, videos and research that feature Tyki W."
---

{% assign featured = site.data.featured %}
{% include featured-list.html heading="Articles" items=featured.articles %}
{% include featured-list.html heading="Videos" items=featured.videos %}
{% include featured-list.html heading="Research" items=featured.research %}
