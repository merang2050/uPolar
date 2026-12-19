"""Run StarDist 2D on a stack of normalised frames. Executed with the separate StarDist (TensorFlow)
environment's Python: python stardist_worker.py IN.npy OUT.npy MODEL_NAME

Kept free of upolar_prep imports so it runs in an environment without the rest of the package.
"""
import sys

import numpy as np


def main(src, dst, model_name):
    import tensorflow as tf
    for g in tf.config.list_physical_devices("GPU"):          # don't grab the whole 4 GB card
        tf.config.experimental.set_memory_growth(g, True)
    from stardist.models import StarDist2D
    model = StarDist2D.from_pretrained(model_name)
    imgs = np.load(src)
    out = np.zeros(imgs.shape[:3], np.int32)
    for i, im in enumerate(imgs):
        x = np.repeat(im[..., None], 3, -1) if "he" in model_name.lower() else im   # H&E model wants RGB
        lab, _ = model.predict_instances(x, n_tiles=model._guess_n_tiles(x), show_tile_progress=False)
        out[i] = lab
    np.save(dst, out)


if __name__ == "__main__":
    main(*sys.argv[1:4])
