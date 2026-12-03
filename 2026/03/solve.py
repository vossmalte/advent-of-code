import numpy as np
from scipy.signal import convolve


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


def getRotatedKernels(size):
    kernels = []
    for i in range(size-1):
        # each i rotates one step to the right
        kernel = np.zeros((size, size), dtype=int)
        # upper left corner goes to the right
        kernel[0][0+i] = 1
        # lower left corner goes up
        kernel[-1-i][0] = 1
        # upper right corner goes down
        kernel[0+i][-1] = 1
        # lower right corner goes left
        kernel[-1][-1-i] = 1
        kernels.append(kernel)
    return kernels


class SquareCounter:
    def __init__(self, fileName: str):
        self.forest = textToNumberArray(fileName)
        self.maximumSquareSize = min(self.forest.shape)

    def countSquares(self, kernel):
        c = convolve(
            self.forest,
            kernel,
            # this is way faster than zero padding
            # because the result array can be much smaller
            mode="valid"
        )
        return int((c == 4).sum())

    def count(self):
        result = 0
        for size in range(2, self.maximumSquareSize+1):
            result += self.countSquares(getKernel(size))
        return result


class SquareCounter2(SquareCounter):
    def count(self):
        result = 0
        for size in range(2, self.maximumSquareSize+1):
            for kernel in getRotatedKernels(size):
                result += self.countSquares(kernel)
        return result


if __name__ == "__main__":
    assert SquareCounter("example2.txt").count() == 2
    assert SquareCounter("example5.txt").count() == 5
    assert SquareCounter("example30.txt").count() == 30
    print("Part 1: ", SquareCounter("input.txt").count())

    assert SquareCounter2("example2_196.txt").count() == 196
    print("Part 2: ", SquareCounter2("input.txt").count())




