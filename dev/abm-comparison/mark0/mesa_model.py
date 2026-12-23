import math
import mesa


# Gualdi, Tarzia, Zamponi & Bouchaud (2015), Mark-0 (JEDC 50, 29-61; f = 1)
class Firm(mesa.Agent):
    def __init__(self, model, p, Y, E):
        super().__init__(model)
        self.W = 1.0
        self.p = p
        self.Y = Y
        self.E = E
        self.a = True
        self.D = Y


class Mark0(mesa.Model):
    def __init__(self, seed, nf):
        super().__init__(seed=seed)
        self.NF = float(nf)
        self.mu = 1.0
        self.c = 0.5
        self.beta = 2.0
        self.gp = 0.1
        self.eta_p = 0.5
        self.eta_m = 0.3
        self.delta = 0.02
        self.Theta = 5.0
        self.phi = 0.1
        rng = self.random
        sumE = 0.0
        self.firms = []
        for _ in range(nf):
            p = 1.0 + 0.2 * (rng.random() - 0.5)
            Y = (1.0 + 0.2 * (rng.random() - 0.5)) * 0.5
            E = Y * 2.0 * rng.random()
            sumE += E
            self.firms.append(Firm(self, p, Y, E))
        self.S = float(nf) - sumE

    def step(self):
        rng = self.random
        NF = self.NF
        mu = self.mu; c = self.c; beta = self.beta; gp = self.gp
        eta_p = self.eta_p; eta_m = self.eta_m; delta = self.delta
        Theta = self.Theta; phi = self.phi
        S = self.S
        firms = self.firms

        sumY = 0.0; sumPY = 0.0; n_act = 0
        for f in firms:
            sumY += f.Y; sumPY += f.p * f.Y
            if f.a:
                n_act += 1
        u = 1.0 - sumY / (mu * NF)
        pbar = sumPY / sumY
        uu = mu * NF * u / n_act

        sumY = 0.0; sumPY = 0.0; sumWY = 0.0
        for f in firms:
            if f.a:
                if f.Y < f.D:
                    if f.p < pbar:
                        f.p *= 1.0 + gp * rng.random()
                    gap = eta_p * (f.D - f.Y)
                    f.Y += gap if gap < uu else uu
                elif f.Y > f.D:
                    if f.p > pbar:
                        f.p *= 1.0 - gp * rng.random()
                    y_new = f.Y - eta_m * (f.Y - f.D)
                    f.Y = y_new if y_new > 0.0 else 0.0
            sumY += f.Y; sumPY += f.p * f.Y; sumWY += f.W * f.Y
        u = 1.0 - sumY / (mu * NF)
        pbar = sumPY / sumY
        CB = c * ((S if S > 0.0 else 0.0) + sumWY)

        exp = math.exp
        inv_pbar = -beta / pbar
        Z = 0.0
        for f in firms:
            if f.a:
                w = exp(inv_pbar * f.p)
                f.D = w
                Z += w
            else:
                f.D = 0.0

        deficit = 0.0
        for f in firms:
            if f.a:
                d = CB * f.D / (f.p * Z)
                f.D = d
                sold = f.Y if f.Y < d else d
                P = f.p * sold - f.W * f.Y
                div = delta * P if (P > 0.0 and f.E + P > 0.0) else 0.0
                S += div - P
                f.E += P - div
                if f.E < -Theta * f.W * f.Y:
                    deficit -= f.E
                    f.E = 0.0; f.a = False; f.Y = 0.0

        Eplus = 0.0
        for f in firms:
            if not f.a and rng.random() < phi:
                r2 = rng.random()
                f.p = pbar
                f.Y = mu * u * r2
                f.E = f.W * f.Y
                f.a = True
                deficit += f.E
            if f.a and f.E > 0.0:
                Eplus += f.E

        if deficit > S and Eplus > 0.0:
            scale = (deficit - S) / Eplus
            for f in firms:
                if f.a and f.E > 0.0:
                    f.E -= f.E * scale
        self.S = S - deficit if S > deficit else 0.0


import os, sys
sys.path.insert(0, os.path.join(os.path.dirname(os.path.abspath(__file__)), ".."))
from bench import bench

def run(seed, nf, ticks):
    m = Mark0(seed, nf)
    for _ in range(ticks):
        m.step()

bench("Mark0,small,Mesa", lambda s: run(s, 500, 500))
bench("Mark0,large,Mesa", lambda s: run(s, 2000, 1000))
