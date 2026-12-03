const content = (await Bun.file('../inputs/2026/Day2/input.txt').text()).trim();

const input = content.split('\n')[0]!.split('');

// console.log(input);

// we start on 'r', so the loop starts on 'o'
const loop = 'oygbvr'.split('');

const circularQueue = function* () {
  while (true) {
    yield* loop;
  }
}

const iterator = circularQueue();

// console.log(iterator.take(12).toArray());

const output: string[] = [];

for (const val of input) {
  while(true) {
    const next = iterator.next();
    output.push(next.value);
    if (next.value === val) break;
  }
}

console.log(output.length);
