import mesa


# Voter model on a ring lattice of degree 6 (Clifford & Sudbury 1973; Holley & Liggett 1975)
class Voter(mesa.Agent):
    def __init__(self, model, opinion):
        super().__init__(model)
        self.opinion = opinion


RING6_OFFS = (-3, -2, -1, 1, 2, 3)


class VoterModel(mesa.Model):
    def __init__(self, seed, n):
        super().__init__(seed=seed)
        self.n = n
        rng = self.random
        self.voters = [Voter(self, 1 if rng.random() < 0.5 else 0) for _ in range(n)]

    def step(self):
        rng = self.random
        n = self.n
        voters = self.voters
        offs = RING6_OFFS
        new_ops = [voters[(i + rng.choice(offs)) % n].opinion for i in range(n)]
        for v, op in zip(voters, new_ops):
            v.opinion = op


import os, sys
sys.path.insert(0, os.path.join(os.path.dirname(os.path.abspath(__file__)), ".."))
from bench import bench

def run(seed, n):
    m = VoterModel(seed, n)
    for _ in range(100):
        m.step()

bench("Voter,small,Mesa", lambda s: run(s, 1000))
bench("Voter,large,Mesa", lambda s: run(s, 10000))
