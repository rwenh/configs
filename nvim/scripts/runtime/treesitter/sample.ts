function greet(name: string, times: number): string {
  if (times > 1) {
    return name.repeat(times);
  }
  return name;
}

class Box {
  value = 1;
}
