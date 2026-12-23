import math
import mesa
from mesa.discrete_space import CellAgent, OrthogonalVonNeumannGrid


# 2D Ising model (checkerboard Metropolis on von Neumann-4 torus, T = 2.27)
class Spin(CellAgent):
    def __init__(self, model, cell, black):
        super().__init__(model)
        self.cell = cell
        self.spin = 1
        self.black = black


class Ising(mesa.Model):
    def __init__(self, seed, side):
        super().__init__(seed=seed)
        self.temp = 2.27
        self.grid = OrthogonalVonNeumannGrid((side, side), torus=True, capacity=1, random=self.random)
        self.black_agents = []
        self.white_agents = []
        for cell in self.grid.all_cells:
            x, y = cell.coordinate
            is_black = (x + y) % 2 == 0
            a = Spin(self, cell, is_black)
            if is_black:
                self.black_agents.append(a)
            else:
                self.white_agents.append(a)

    def step(self):
        rng = self.random
        inv_t = 1.0 / self.temp
        exp = math.exp
        for grp in (self.black_agents, self.white_agents):
            for a in grp:
                nbr = 0
                for c in a.cell.neighborhood:
                    nbr += c.agents[0].spin
                ediff = 2 * a.spin * nbr
                if ediff <= 0 or rng.random() < exp(-ediff * inv_t):
                    a.spin = -a.spin


import os, sys
sys.path.insert(0, os.path.join(os.path.dirname(os.path.abspath(__file__)), ".."))
from bench import bench

def run(seed, side, ticks):
    m = Ising(seed, side)
    for _ in range(ticks):
        m.step()

bench("Ising,small,Mesa", lambda s: run(s, 30, 100))
bench("Ising,large,Mesa", lambda s: run(s, 60, 200))
