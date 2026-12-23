import mesa
from mesa.discrete_space import CellAgent, OrthogonalMooreGrid


# Spatial Prisoner's Dilemma (Nowak & May 1992, Nature 359, 826-829)
class Player(CellAgent):
    def __init__(self, model, cell, coop):
        super().__init__(model)
        self.cell = cell
        self.coop = coop
        self.payoff = 0.0


class SpatialPD(mesa.Model):
    def __init__(self, seed, side):
        super().__init__(seed=seed)
        self.b = 1.85
        self.grid = OrthogonalMooreGrid((side, side), torus=True, capacity=1, random=self.random)
        rng = self.random
        self.players = [
            Player(self, cell, 1 if rng.random() < 0.5 else 0)
            for cell in self.grid.all_cells
        ]

    def step(self):
        b = self.b
        players = self.players
        for a in players:
            kc = 0
            for c in a.cell.neighborhood:
                kc += c.agents[0].coop
            a.payoff = float(kc + 1) if a.coop == 1 else b * kc
        next_c = []
        for a in players:
            best_c = a.payoff if a.coop == 1 else -1.0
            best_d = a.payoff if a.coop == 0 else -1.0
            for c in a.cell.neighborhood:
                nb = c.agents[0]
                if nb.coop == 1:
                    if nb.payoff > best_c:
                        best_c = nb.payoff
                else:
                    if nb.payoff > best_d:
                        best_d = nb.payoff
            if best_c > best_d:
                next_c.append(1)
            elif best_d > best_c:
                next_c.append(0)
            else:
                next_c.append(a.coop)
        for a, nc in zip(players, next_c):
            a.coop = nc


import os, sys
sys.path.insert(0, os.path.join(os.path.dirname(os.path.abspath(__file__)), ".."))
from bench import bench

def run(seed, side, ticks):
    m = SpatialPD(seed, side)
    for _ in range(ticks):
        m.step()

bench("SpatialPD,small,Mesa", lambda s: run(s, 30, 100))
bench("SpatialPD,large,Mesa", lambda s: run(s, 60, 200))
