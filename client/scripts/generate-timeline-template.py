#!/usr/bin/env python3
"""Regenerate the timeline template for a given year.

Usage: python3 client/scripts/generate-timeline-template.py 2028

Weeks are ISO weeks (Monday start); each week belongs to the month its
Thursday falls in. Also update "Timeline YYYY" in Translation.elm,
i18n/terms.po and i18n/*.json (Marathi uses Devanagari digits).
"""
import datetime as dt
import json
import pathlib
import sys

OUT = pathlib.Path(__file__).resolve().parent.parent / "src/static/templates/timeline.json"
MONTHS = [
    "January", "February", "March", "April", "May", "June",
    "July", "August", "September", "October", "November", "December",
]
DAYS = ["Monday", "Tuesday", "Wednesday", "Thursday", "Friday", "Saturday", "Sunday"]


def short(d):
    return f"{MONTHS[d.month - 1][:3]} {d.day}"


def node(content, children=()):
    return {"content": content, "children": list(children)}


def build(year):
    monday = dt.date(year, 1, 4)
    monday -= dt.timedelta(monday.weekday())  # Monday of ISO week 1
    weeks = []
    while (monday + dt.timedelta(3)).year == year:
        weeks.append(monday)
        monday += dt.timedelta(7)

    def week(n, start):
        days = [start + dt.timedelta(i) for i in range(7)]
        return node(
            f"### Week {n}\n{short(days[0])} - {short(days[-1])}",
            (node(f"#### {DAYS[i]}\n{d.isoformat()}") for i, d in enumerate(days)),
        )

    months = [
        node(
            f"## {MONTHS[m - 1]}",
            (week(n, w) for n, w in enumerate(weeks, 1) if (w + dt.timedelta(3)).month == m),
        )
        for m in range(1, 13)
    ]
    quarters = [node(f"# Q{q + 1}, {year}", months[q * 3 : q * 3 + 3]) for q in range(4)]
    return [node(f"# {year}", quarters)]


if __name__ == "__main__":
    if len(sys.argv) != 2:
        sys.exit(__doc__)
    OUT.write_text(json.dumps(build(int(sys.argv[1])), indent=2, ensure_ascii=False))
    print(f"Wrote {OUT}")
