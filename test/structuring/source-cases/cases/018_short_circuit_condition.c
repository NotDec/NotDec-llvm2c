extern void sink(int);

int short_circuit_condition(int x, int y) {
  if ((x > 10 && y < 20) || (x < -10 && y > -20)) {
    sink(1);
  } else {
    sink(0);
  }
  return x + y;
}
