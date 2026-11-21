# Compare three ways to compute the sampled triangle's DFT.
#
# Compute the same frequency coefficients using a direct sum, a matrix
# of powers of a root of unity, and NumPy's FFT. Check their agreement,
# compare with the post's analytical coefficients, and reconstruct the
# samples using a direct inverse DFT, the inverse DFT matrix, and the
# post's real sine series. Compare the reconstructed samples with the input.
#
# x[n] denotes time samples; X[k] denotes frequency coefficients.
#
# Run with: python3 sampled-triangle-dft.py
# Add --plot to display the signal and DFT plots.
# Requires NumPy and Matplotlib.
#
# Eli Bendersky [https://eli.thegreenplace.net]
# This code is in the public domain.
import argparse

import matplotlib.pyplot as plt
import numpy as np


def dft(x):
    """Return X[k] = sum_n x[n] exp(-2 pi i k n / N), in O(N**2)."""
    N = len(x)
    n = np.arange(N)
    X = np.empty(N, dtype=complex)
    for k in range(N):
        weights = np.exp(-2j * np.pi * k * n / N)
        X[k] = np.sum(x * weights)
    return X


def dft_matrix(N):
    """Construct F[k, n] = W_N**(k*n), where W_N = exp(-2 pi i / N)."""
    # W_N is a primitive N-th root of unity: W_N**N = 1.
    # Its powers give all N roots of z**N - 1 = 0.
    root = np.exp(-2j * np.pi / N)
    indices = np.arange(N)
    # Rows correspond to frequency bins k; columns to sample indices n.
    exponents = np.outer(indices, indices)
    return root**exponents


def dft_via_matrix(x):
    """Compute the DFT as F @ x; uses O(N**2) time and matrix storage."""
    return dft_matrix(len(x)) @ x


def idft_matrix(N):
    """Construct F^{-1}[n, k] = exp(2 pi i n k / N) / N."""
    # The DFT columns are orthogonal: F.conj().T @ F = N * I.
    # Thus its inverse is the conjugate transpose divided by N.
    return dft_matrix(N).conj().T / N


def idft_via_matrix(X):
    """Reconstruct the samples as F^{-1} @ X."""
    return idft_matrix(len(X)) @ X


def plot_signal(x, title="t[n]"):
    """Plot the samples passed to the DFT in the post's style."""
    n = np.arange(len(x))
    fig, ax = plt.subplots(figsize=(7.6, 5.1), facecolor="#f7f7f7")
    fig.subplots_adjust(left=0.06, right=0.94, bottom=0.09, top=0.91)
    ax.set_facecolor("#fbfbfb")
    ax.plot(
        n,
        x,
        "o",
        color="#1f77b4",
        alpha=0.65,
        markersize=6.5,
        markeredgewidth=0,
        clip_on=False,
        zorder=3,
    )
    ax.set_xlim(0, len(x))
    ax.set_ylim(-2, 2)
    ax.set_xticks(np.arange(len(x) + 1))
    ax.set_yticks(np.arange(-2, 3))
    ax.grid(axis="y", color="#ddd", linewidth=0.75)
    # Label every sample, but draw vertical grid lines only every three samples.
    ax.vlines(np.arange(3, len(x), 3), -2, 2, color="#ddd", linewidth=0.75)
    ax.axhline(0, color="#777", linewidth=0.75)
    for spine in ax.spines.values():
        spine.set_color("#777")
        spine.set_linewidth(0.75)
    ax.tick_params(color="#777", labelcolor="#555", labelsize=9)
    ax.set_title(title, loc="left", color="#555", fontsize=11, pad=10)
    ax.set_xlabel("n", color="#555", fontsize=11)
    ax.xaxis.set_label_coords(1.04, -0.02)
    return fig, ax


def plot_dft(X, title="DFT coefficients"):
    """Plot magnitude and phase in radians; return figure and axes."""
    k = np.arange(len(X))
    magnitude = np.abs(X)
    # Phase is undefined at zero magnitude; ignore floating-point noise.
    nonzero = magnitude > 1e-12
    phase = np.angle(X[nonzero])

    fig, axes = plt.subplots(
        2,
        1,
        sharex=True,
        figsize=(7.6, 6),
        constrained_layout=True,
        facecolor="#f7f7f7",
    )
    fig.suptitle(title, color="#555", fontsize=12)
    for ax, bins, values, subtitle in (
        (axes[0], k, magnitude, "Magnitude"),
        (axes[1], k[nonzero], phase, "Phase (nonzero coefficients)"),
    ):
        # An all-zero signal has no defined phases to plot.
        if len(bins):
            markers, stems, _ = ax.stem(bins, values, basefmt=" ")
            plt.setp(
                markers,
                color="#1f77b4",
                alpha=0.65,
                markersize=6.5,
                markeredgewidth=0,
                zorder=3,
            )
            plt.setp(stems, color="#1f77b4", alpha=0.65, linewidth=1)
        ax.set_facecolor("#fbfbfb")
        ax.set_axisbelow(True)
        ax.grid(axis="y", color="#ddd", linewidth=0.75)
        for bin_index in k[::3]:
            ax.axvline(bin_index, color="#ddd", linewidth=0.75, zorder=0)
        ax.axhline(0, color="#777", linewidth=0.75)
        for spine in ax.spines.values():
            spine.set_color("#777")
            spine.set_linewidth(0.75)
        ax.tick_params(color="#777", labelcolor="#555", labelsize=9)
        ax.set_title(subtitle, loc="left", color="#555", fontsize=11, pad=10)
    axes[0].set_ylabel("|X[k]|", color="#555", fontsize=11)
    axes[1].set_ylabel("Phase (radians)", color="#555", fontsize=11)
    axes[1].set_yticks(
        [-np.pi, -np.pi / 2, 0, np.pi / 2, np.pi],
        [r"$-\pi$", r"$-\pi/2$", "0", r"$\pi/2$", r"$\pi$"],
    )
    axes[1].set_ylim(-np.pi, np.pi)
    axes[1].set_xlabel("Frequency bin k", color="#555", fontsize=11)
    axes[1].set_xticks(k)
    axes[1].set_xlim(-0.5, len(X) - 0.5)
    return fig, axes


def explore_spectral_leakage(x, sample_count=10, *, plot=False):
    """Check a truncated signal's DFT and reconstruction, optionally plotting them."""
    if not 1 <= sample_count <= len(x):
        raise ValueError("sample_count must be between 1 and len(x)")
    retained = x[:sample_count]
    N = len(retained)
    X = dft(retained)
    np.testing.assert_allclose(X, np.fft.fft(retained), atol=1e-12, rtol=0)
    reconstructed = idft_via_matrix(X)
    np.testing.assert_allclose(reconstructed, retained, atol=1e-12, rtol=0)
    np.testing.assert_allclose(reconstructed, np.fft.ifft(X), atol=1e-12, rtol=0)

    print(
        f"\nFirst {N} samples: maximum reconstruction error: "
        f"{np.max(np.abs(reconstructed - retained)):.2e}"
    )

    if plot:
        plot_signal(retained, title=f"First {N} triangle samples")
        plot_dft(X, title=f"DFT of the first {N} triangle samples")
    return X, reconstructed


def main():
    parser = argparse.ArgumentParser(description="Compare sampled triangle DFTs.")
    parser.add_argument(
        "--plot", action="store_true", help="display signal and DFT plots"
    )
    args = parser.parse_args()

    # One period of t_d[n] = t(n/3), starting at n = 0.
    x = np.array([0, 1, 2, 3, 2, 1, 0, -1, -2, -3, -2, -1]) / 3
    N = len(x)
    X = dft(x)
    X_matrix = dft_via_matrix(x)
    np.testing.assert_allclose(X_matrix, X, atol=1e-12, rtol=0)
    # NumPy's default forward FFT uses the same sign and normalization
    # as our direct DFT: a negative exponent and no factor of 1/N.
    X_fft = np.fft.fft(x)
    np.testing.assert_allclose(X_fft, X, atol=1e-12, rtol=0)
    np.testing.assert_allclose(X_fft, X_matrix, atol=1e-12, rtol=0)

    print("Samples:", np.array2string(x, precision=3, floatmode="fixed"))
    print("\n k          Re X[k]          Im X[k]")
    for k, value in enumerate(X):
        print(f"{k:2d} {value.real:17.3f} {value.imag:17.3f}")

    # Real samples imply conjugate symmetry: X[N-k] = conjugate(X[k]).
    # This triangle also has odd symmetry, so its nonzero coefficients
    # are purely imaginary (up to floating-point roundoff).
    # The post uses sine coefficients b_k. Since a_k = -i b_k / 2
    # and X[k] = N a_k, the positive-frequency bins are -i N b_k / 2.
    b = [(4 + 2 * np.sqrt(3)) / 9, -1 / 9, (4 - 2 * np.sqrt(3)) / 9]
    expected = np.zeros(N, dtype=complex)
    for k, coefficient in zip([1, 3, 5], b):
        expected[k] = -1j * N * coefficient / 2
        expected[N - k] = expected[k].conjugate()
    np.testing.assert_allclose(X, expected, atol=1e-12, rtol=0)

    # Direct inverse DFT: reverse the sign and divide by N.
    # This is the post's DTFS reconstruction with X[k] = N*a_k.
    # Each conjugate pair contributes a real quantity. Here, writing
    # theta = 2*pi*k*n/N, the pair is specifically
    #   (X[k]*exp(i*theta) + X[N-k]*exp(-i*theta)) / N
    #     = (-i*b_k/2)*exp(i*theta) + (i*b_k/2)*exp(-i*theta)
    #     = b_k*sin(theta).
    # The unpaired bins k=0 and k=N/2 are both zero for this triangle.
    k = np.arange(N)
    reconstructed = np.array(
        [np.sum(X * np.exp(2j * np.pi * k * n / N)) / N for n in range(N)]
    )
    np.testing.assert_allclose(reconstructed, x, atol=1e-12, rtol=0)

    # Matrix inverse DFT: rows are sample indices n, columns are bins k.
    reconstructed_matrix = idft_via_matrix(X)
    np.testing.assert_allclose(reconstructed_matrix, x, atol=1e-12, rtol=0)
    np.testing.assert_allclose(reconstructed_matrix, reconstructed, atol=1e-12, rtol=0)

    # The same reconstruction, explicitly using the post's three real sines.
    # It is exact at integer n. Evaluating this expression between samples
    # need not reproduce the original continuous triangle.
    n = np.arange(N)
    sine_reconstructed = sum(
        coefficient * np.sin(2 * np.pi * harmonic * n / N)
        for harmonic, coefficient in zip([1, 3, 5], b)
    )
    np.testing.assert_allclose(sine_reconstructed, reconstructed, atol=1e-12, rtol=0)
    np.testing.assert_allclose(
        reconstructed_matrix, sine_reconstructed, atol=1e-12, rtol=0
    )

    print("\n n              x[n]     Re matrix IDFT     Im matrix IDFT")
    for n, (sample, value) in enumerate(zip(x, reconstructed_matrix)):
        print(f"{n:2d} {sample:17.3f} {value.real:18.3f} {value.imag:18.3f}")

    print("\nDFT matches the post's coefficients.")
    print(
        f"Matrix DFT matches direct DFT; maximum difference: {np.max(np.abs(X_matrix - X)):.2e}"
    )
    print(
        f"NumPy FFT matches direct DFT; maximum difference: {np.max(np.abs(X_fft - X)):.2e}"
    )
    print(
        f"NumPy FFT matches matrix DFT; maximum difference: {np.max(np.abs(X_fft - X_matrix)):.2e}"
    )
    print("Inverse DFT matches the post's real three-term sine reconstruction.")
    print(f"Maximum imaginary residual: {np.max(np.abs(reconstructed.imag)):.2e}")
    print(f"Maximum reconstruction error: {np.max(np.abs(reconstructed - x)):.2e}")
    print(
        "Matrix inverse DFT matches direct inverse DFT; maximum difference: "
        f"{np.max(np.abs(reconstructed_matrix - reconstructed)):.2e}"
    )
    print(
        "Maximum matrix reconstruction error: "
        f"{np.max(np.abs(reconstructed_matrix - x)):.2e}"
    )

    if args.plot:
        plot_signal(x)
        plot_dft(X, title="DFT of the sampled triangle")
    explore_spectral_leakage(x, plot=args.plot)
    if args.plot:
        plt.show()


if __name__ == "__main__":
    main()
