const content = (await Bun.file('../inputs/2026/Day1/input.txt').text()).trim();

const lines = content.split('\n').map(v => Number.parseInt(v, 10));

// console.log(lines);

const collection = lines.reduce((acc, val) => {
  const current = acc.get(val);
  if (current == null) {
    acc.set(val, 1);
  } else {
    acc.set(val, current + 1);
  }

  return acc;
}, new Map<number, number>());

const leastCommon = Array.from(collection).sort(([_leftVal, leftCount], [_rightVal, rightCount]) => {
  if (leftCount < rightCount) return -1;
  if (leftCount > rightCount) return 1;
  return 0;
});

const mostCommon = leastCommon.toReversed();

const answer1 = mostCommon[0][0] * mostCommon[1][0] * mostCommon[2][0];

console.log(answer1);

const answer2 = leastCommon[0][0] * leastCommon[1][0] * leastCommon[2][0];

console.log(answer2);
