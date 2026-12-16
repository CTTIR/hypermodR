"""Small, bounded CPU regression runner with data-only parameters."""
import json
from pathlib import Path
import sys

import torch

sys.path.insert(0, str(Path(__file__).resolve().parent.parent))
from temporal import TemporalReference


def run(request):
    torch.set_num_threads(1)
    torch.set_num_interop_threads(1)
    torch.manual_seed(request["seed"])
    torch.use_deterministic_algorithms(True)
    x = torch.tensor(request["x"], dtype=torch.float32)
    if x.ndim != 2 or not torch.isfinite(x).all():
        raise ValueError("invalid features")
    net = TemporalReference(request["family"], x.shape[1], outputs=1)
    groups = []
    for group in request["groups"]:
        index = torch.tensor(group["index"], dtype=torch.long)
        ticks = torch.tensor(group["elapsed"], dtype=torch.float32)
        if len(ticks) != len(index) or not torch.isfinite(ticks).all() or (ticks.diff() <= 0).any():
            raise ValueError("clock collapsed in float32")
        groups.append((index, ticks))

    def predict():
        result = torch.zeros(x.shape[0])
        for indices, t in groups:
            result[indices] = net(x[indices][None], t)[0, :, 0]
        return result

    if request["operation"] == "fit":
        y = torch.tensor(request["target"], dtype=torch.float32)
        optimizer = torch.optim.Adam(net.parameters(), lr=request["rate"])
        for _ in range(request["epochs"]):
            optimizer.zero_grad()
            yhat = predict()
            loss = torch.stack([((yhat[i] - y[i]) ** 2).mean() for i, t in groups]).mean()
            if not torch.isfinite(loss):
                raise ValueError("nonfinite training loss")
            loss.backward()
            optimizer.step()
        return dict(state={k: v.detach().tolist() for k, v in net.state_dict().items()},
                    torch=str(torch.__version__), loss=loss.item())
    if request["operation"] != "predict" or str(torch.__version__) != request["version"]:
        raise ValueError("incompatible runtime")
    net.load_state_dict({k: torch.tensor(v) for k, v in request["state"].items()}, strict=True)
    net.eval()
    with torch.no_grad():
        return dict(values=predict().tolist())


if __name__ == "__main__":
    payload = json.loads(Path(sys.argv[1]).read_text())
    Path(sys.argv[2]).write_text(json.dumps(run(payload), allow_nan=False))
