import mesa


class Person(mesa.Agent):
    def __init__(self, model, infected, avg_recovery):
        super().__init__(model)
        self.state = 1 if infected else 0          # 0 susceptible, 1 infected, 2 recovered
        self.sick_for = 0
        self.recover_after = max(1.0, model.random.gauss(avg_recovery, avg_recovery / 4))


class SIR(mesa.Model):
    def __init__(self, seed, n, inf_p=0.4, rec_p=0.5, avg_recovery=30):
        super().__init__(seed=seed)
        self.inf_p, self.rec_p = inf_p, rec_p
        self.people = [Person(self, i < n // 100, avg_recovery) for i in range(n)]

    def step(self):
        """Everyone meets one random other agent; infections use the states at the tick's start."""
        people, n, rnd = self.people, len(self.people), self.random
        newly = []
        for i, a in enumerate(people):
            if a.state != 0:
                continue
            j = rnd.randrange(n - 1)
            j += j >= i
            if people[j].state == 1 and rnd.random() < self.inf_p:
                newly.append(a)
        for a in newly:
            a.state = 1
        for a in people:
            if a.state == 1:
                a.sick_for += 1
                if a.sick_for > a.recover_after and rnd.random() < self.rec_p:
                    a.state = 2


import os, sys
sys.path.insert(0, os.path.join(os.path.dirname(os.path.abspath(__file__)), ".."))
from bench import bench

def run(seed, n):
    m = SIR(seed, n)
    for _ in range(100):
        m.step()

bench("SIR,small,Mesa", lambda s: run(s, 1000))
bench("SIR,large,Mesa", lambda s: run(s, 10000))
