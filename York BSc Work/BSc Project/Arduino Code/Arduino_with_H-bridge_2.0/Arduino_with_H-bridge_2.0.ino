int speedy = 0;
int fadeAmount = 5;

void setup() {
  pinMode(9, OUTPUT);
  pinMode(10, OUTPUT);
}

void loop() {
  if (-20 <= speedy <= 0){
    digitalWrite(9, abs(speedy));
    digitalWrite(10, LOW);
  }
  if (20 >= speedy > 0){
    digitalWrite(9, LOW);
    digitalWrite(10, abs(speedy));
  }
  speedy = speedy + fadeAmount;
  if (speedy <= -20 || speedy >= 20) {
    fadeAmount = -fadeAmount;
  }
  delay(100);
  Serial.println(speedy);
}
