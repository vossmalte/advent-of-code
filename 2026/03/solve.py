import numpy as np
from scipy.ndimage import convolve


def mapArr(op, a):
    return np.array(list(map(op, a.flat))).reshape(a.shape)


def textToNumberArray(fileName):
    arr = np.genfromtxt(
        fileName,
        dtype=np.dtype("<U1"),
        delimiter=1,
        comments=None
    )
    # convert to numbers
    return mapArr(lambda c: 0 if c == "." else 1, arr)


def getKernel(size):
    kernel = np.zeros((size, size), dtype=int)
    kernel[0][0] = 1
    kernel[-1][0] = 1
    kernel[0][-1] = 1
    kernel[-1][-1] = 1
    return kernel


class SquareCounter:
    def __init__(self, fileName: str):
        self.forest = textToNumberArray(fileName)
        self.maximumSquareSize = min(self.forest.shape)

    def countSquares(self, size):
        c = convolve(
            self.forest,
            getKernel(size),
            mode="constant"
        )
        return int((c == 4).sum())

    def count(self):
        result = 0
        for size in range(2, self.maximumSquareSize+1):
            result += self.countSquares(size)
        return result


if __name__ == "__main__":
    assert SquareCounter("example2.txt").count() == 2
    assert SquareCounter("example5.txt").count() == 5
    assert SquareCounter("example30.txt").count() == 30
    print("Part 1: ", SquareCounter("input.txt").count())




