"""Run: python test_model.py"""
import pandas as pd

import model


def line(id, season, GP, MPG, FGM, FGA, **kw):
    base = dict(PTS=15, REB=5, AST=3, STL=1, BLK=0.5, TO=2, FTM=2, FTA=2.5)
    return dict(id=id, season=season, source="actual", GP=GP, MPG=MPG, FGM=FGM, FGA=FGA, **{**base, **kw}, **{"3PM": 1.5})


stats = pd.DataFrame(
    [line(i, s, 70, 30, 6, 13) for i in range(2, 40) for s in (2024, 2025, 2026)]
    + [line(1, s, 70, 30, 9, 15) for s in (2024, 2025, 2026)]       # 60% on 15 shots
    + [line(99, s, 70, 30, 1.8, 3) for s in (2024, 2025, 2026)]      # 60% on 3 shots
    + [line(50, 2024, 80, 30, 6, 13), line(50, 2025, 20, 30, 6, 13), line(50, 2026, 78, 30, 6, 13)])  # one injury year

proj = model.project(stats, 2027).set_index("id")
v = model.value(proj.reset_index(), model.CATS["9-cat H2H"], 30).set_index("id")
assert v.loc[1, "z_FG%"] > 2 * v.loc[99, "z_FG%"], "volume should matter for FG%"
assert proj.loc[50, "GP"] > proj.loc[2, "GP"] - 3, "one injury season shouldn't sink availability"

schedule = pd.DataFrame({"team_id": 1, "date": pd.date_range("2026-10-21", periods=82, freq="2D").strftime("%Y-%m-%d")})
players = pd.DataFrame({"id": [1, 2, 3], "team_id": 1})
injuries = pd.DataFrame({"id": [2, 3], "status": "Out", "return_date": ["2026-11-20", "2027-01-01"],
                         "season_out": [False, True], "note": ""})
left = model._games_left(pd.Index([1, 2, 3]), injuries, schedule, players, "2026-10-01")
assert list(left) == [82, 67, 0], left
# in-season: one 40-point game shouldn't turn a 10-point scorer into a star, a full season of 20s should move him most of the way
prior = pd.DataFrame({"id": [7], "MPG": [25.0], "health": [0.8], **{c: [10.0 if c == "PTS" else 2.0] for c in model.COUNT}})
def game(day, pts, mins=25.0):
    return {"id": 7, "day": day, "team_id": 1, "MPG": mins, **{c: (pts if c == "PTS" else 2.0) for c in model.COUNT}}
one = model.in_season(prior, pd.DataFrame([game(1, 40)]), 2, **model.IN_SEASON).iloc[0]
season = model.in_season(prior, pd.DataFrame([game(d, 20) for d in range(1, 120, 2)]), 120, **model.IN_SEASON).iloc[0]
none = model.in_season(prior, pd.DataFrame([game(1, 40)]).iloc[:0], 1, **model.IN_SEASON).iloc[0]
assert 10 < one.PTS < 15, one.PTS
assert season.PTS > 17, season.PTS
assert abs(none.PTS - 10) < 1e-9, none.PTS
# weekly totals: A scored 15 in game 1 of 3 (10 ppg projected); B scored 0, then ruled out past the week
opener = pd.Timestamp("2026-10-20")
sched = pd.DataFrame({"team_id": 1, "date": ["2026-10-20", "2026-10-22", "2026-10-24"]})
wk_games = pd.DataFrame([{**game(1, 15), "id": 7}, {**game(1, 0), "id": 8}])
proj = pd.DataFrame({"id": [7, 8], "MPG": 25.0, **{c: 10.0 if c == "PTS" else 2.0 for c in model.COUNT}})
inj = pd.DataFrame({"id": [8], "status": ["Out"], "return_date": ["2026-11-03"], "season_out": [False], "note": ""})
pl = pd.DataFrame({"id": [7, 8], "team_id": 1})
wk = model.week(proj, wk_games, sched, inj, pl, "2026-10-19", "2026-10-25", opener)
assert abs(wk.loc[7, "PTS"] - (15 + 2 * model.P_PLAY * 10)) < 1e-9, wk.loc[7, "PTS"]
assert wk.loc[8, "PTS"] == 0 and wk.loc[8, "g_left"] == 0, wk.loc[8]
assert wk.loc[7, "g_played"] == 1 and wk.loc[7, "g_left"] == 2, wk.loc[7]  # shown as whole games
# refresh: pulled 9 pm, it's 8 am next day -> stale (last night's games); pulled 4 am, now 8 am -> fresh
import espn
et = lambda t: pd.Timestamp(t, tz="America/New_York")
assert espn.stale(et("2026-10-21 21:00").timestamp(), et("2026-10-22 08:00"))
assert not espn.stale(et("2026-10-22 04:00").timestamp(), et("2026-10-22 08:00"))
assert espn.stale(et("2026-10-22 04:00").timestamp(), et("2026-10-22 11:00"))  # 6h cap
# matchup odds: mirror teams = coin flip; FT% barely moves for a low-volume shooter
cats9 = model.CATS["9-cat H2H"]
gm = [[20, 8, 5, 1, 1, 2, 2, 7, 15, 4, 5]] * 30
cat_odds, p = model.week_odds({}, gm, {}, gm, cats9)
assert abs(p - 0.5) < 1e-9 and (cat_odds.p_win - 0.5).abs().max() < 1e-9, p
ft_guy = [[2, 1, 1, 0, 0, 0, 0, 1, 2, 0.95, 1]] * 3  # 95% FT on 1 attempt a game, 3 games
better, _ = model.week_odds({}, gm + ft_guy, {}, gm, cats9)
assert better.loc["FT%", "p_win"] < 0.56, better.loc["FT%", "p_win"]
# a huge midweek lead is never called 100%; one player's 10 games share his projection error (more spread than 10 players)
up, p = model.week_odds({"PTS": 900, "3PM": 120}, gm, {}, gm, cats9)
assert up.p_win.max() <= 0.99 and p <= 0.99, (up.p_win.max(), p)
one = model.week_odds({}, gm[:10], {"PTS": 150}, [], ["PTS"], ids=[1] * 10)[0].p_win.iloc[0]
ten = model.week_odds({}, gm[:10], {"PTS": 150}, [], ["PTS"], ids=list(range(10)))[0].p_win.iloc[0]
assert one < ten, (one, ten)
# same lead is less certain early in the week (FT% most), unchanged with 2 days left
lead = {"FTM": 30, "FTA": 36}
early = model.week_odds(lead, gm, {"FTM": 24, "FTA": 36}, gm, cats9, days_left=6)[0].p_win["FT%"]
late = model.week_odds(lead, gm, {"FTM": 24, "FTA": 36}, gm, cats9, days_left=2)[0].p_win["FT%"]
assert 0.5 < early < late, (early, late)
# defense vs. position: team 2 gives up 50% more points to PGs than they usually score; more shrink = closer to 1
dg = pd.DataFrame([{"id": p, "day": day, "team_id": 9, "opp_id": float(o), "pos": "PG", "MPG": 30.0,
                    **{c: 1.0 for c in model.COUNT}, "PTS": 30.0 if o == 2 else 20.0}
                   for day in range(1, 41) for p, o in ((1, 1 + day % 2), (3, 2 - day % 2))])
loose, tight = model.dvp(dg, 41, None, {c: 1 for c in model.COUNT}), model.dvp(dg, 41, None, {c: 100 for c in model.COUNT})
assert loose.PTS[(2.0, "PG")] > tight.PTS[(2.0, "PG")] > 1 > tight.PTS[(1.0, "PG")], (loose.PTS, tight.PTS)
assert abs(loose.REB[(2.0, "PG")] - 1) < 1e-9  # nothing unusual in rebounds
k, gain = model.fit_dvp(dg, 41, None)
assert k.PTS < model.DVP_K[-1] and gain.PTS > 0, (k.PTS, gain.PTS)  # a real, steady effect is kept
print("ok")
