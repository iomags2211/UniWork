int motor = 9;           // the PWM pin the signal to the FET is attached to
int speedy = 0;    // how speedy the motor is
int fadeAmount = 5;    // how many points to fade the motor by

// the setup routine runs once when you press reset:
void setup() {
  // declare pin 9 to be an output:
  pinMode(motor, OUTPUT);
  Serial.begin(9600);
}

// the loop routine runs over and over again forever:
void loop() {
  // set the pwm value of pin 9:
  analogWrite(motor, speedy);
  Serial.print("speed = ");
  Serial.println(speedy);

  // change the speediness for next time through the loop:
  speedy = speedy + fadeAmount;

  // reverse the direction of the fading at the ends of the fade:
  if (speedy <= 0 || speedy >= 255) {
    fadeAmount = -fadeAmount;
  }
  // wait for 30 milliseconds to see the dimming effect
  delay(30);
}
