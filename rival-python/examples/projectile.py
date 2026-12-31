"""A small projectile model built from typed Rival expressions."""

import rival as r


with r.machine() as model:
    speed = model.real_var("speed")
    time = model.real_var("time")

    angle = r.PI / r.real_lit(4)  # 45 degrees, in radians
    gravity = r.real_lit("9.81")
    height = (speed * r.sin(angle) * time
              - gravity * time**r.real_lit(2) / r.real_lit(2))
    above_ground = height > r.real_lit(0)
    visible_height = above_ground.ite(height, r.real_lit(0))

    model.add(height, dtype=r.float64)
    model.add(visible_height, dtype=r.float64)
    model.add(r.round(height), dtype=r.float64)
    model.add(above_ground, dtype=r.bool)

    print(model.apply(20, 1)) # (9.23713562373095, 9.23713562373095, 9.0, True)
    print(model.apply(20, 4)) # (-21.911457505076196, 0.0, -22.0, False)
