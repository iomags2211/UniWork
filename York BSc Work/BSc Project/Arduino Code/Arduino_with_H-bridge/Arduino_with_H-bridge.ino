int speedy = 0;
int fadeAmount = 5;

void setup() {
  pinMode(9, OUTPUT);
  pinMode(10, OUTPUT);
  Serial.begin(115200);
}

void loop() {
  if (speedy < 0){
    analogWrite(9, abs(speedy));
    digitalWrite(10, LOW);
  }
  if (speedy > 0){
    analogWrite(10, abs(speedy));
    digitalWrite(9, LOW);
  }
  speedy = speedy + fadeAmount;
  if (speedy <= -50 || speedy >= 50) {
    fadeAmount = -fadeAmount;
  }
  delay(100);
  Serial.println(speedy);
}
