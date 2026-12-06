# tykiww.github.io

Personal site for Tyki Wada, built with [Jekyll](https://jekyllrb.com/) and
hosted on GitHub Pages from the `master` branch: https://tykiww.github.io

## Layout

| Path | What it is |
| --- | --- |
| `_posts/` | Analytics write-ups (R). Filename date is the post date. |
| `_layouts/`, `_includes/` | Page templates and partials |
| `_sass/`, `assets/css/main.scss` | Styles |
| `_data/navigation.yml` | Top navigation links |
| `about/`, `blog/`, `projects/` | Top-level pages |

Posts set an explicit `permalink` when two titles would otherwise collide
(the site default is `/:title/`).

## Run locally

```sh
bundle install
bundle exec jekyll serve   # http://localhost:4000
```

No Ruby handy? Use Docker:

```sh
docker run --rm -v "$PWD":/srv/jekyll -p 4000:4000 ruby:3.3 bash -c \
  "cd /srv/jekyll && bundle install && bundle exec jekyll serve --host 0.0.0.0"
```

`Gemfile.lock` is committed so local builds use the same gem versions
everywhere (it needs Ruby 3.x). GitHub Pages builds with its own pinned
versions regardless. To pick up newer ones, run `bundle update github-pages`
and commit the result.
