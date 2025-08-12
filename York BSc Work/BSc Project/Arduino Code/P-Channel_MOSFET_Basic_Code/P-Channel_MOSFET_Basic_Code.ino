void setup() {
  // Set pin 9 as Digital Output
  pinMode(9, OUTPUT);
}

void loop() {
  // turn MOSFET OFF
  digitalWrite(9, HIGH);
  delay(5000);

  // turn MOSFET ON
  digitalWrite(9, LOW);
  delay(5000);
}
