const int analogInPin = A0;  // Analog input pin that the potentiometer is attached to
const int motor = 9; // Analog output pin that the motor is attached to

int sensorValue = 0;        // value read from the pot
int speedy = 0;        // value output to the PWM (analog out)

void setup() {
  // declare pin 9 to be an output:
  pinMode(motor, OUTPUT);
}

void loop() {
  // read the analog in value:
  sensorValue = analogRead(analogInPin);
  // map it to the range of the analog out:
  speedy = map(sensorValue, 0, 1023, 0, 255);
  // change the analog out value:
  analogWrite(motor, speedy);

  // wait 2 milliseconds before the next loop for the analog-to-digital
  // converter to settle after the last reading:
  delay(2);
}
