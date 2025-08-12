#include <PID_v1.h> // calls the PID library to be used

const int analogIn = A0; // defines A0 as LDR input (with 10K resistor)
const int LEDOut = 9; // defines D9 as LED output (with 220 resistor)

double Setpoint, Input, Output; // double provides high accuracy in variable values
double Kp = 0.1, Ki = 0.05, Kd = 0.01; // PID values to be changed appropriately
double LEDOutput = 0; // initialises the LEDOutput variable at zero
PID myPID(&Input, &Output, &Setpoint, Kp, Ki, Kd, REVERSE); // calls up the PID code

void setup()
{
  Input = analogRead(analogIn); // read the value at A0 pin
  Setpoint = 100; // define the target setpoint
  myPID.SetMode(AUTOMATIC); 
  myPID.SetOutputLimits(-150,150); // limits output values and allows negatives to correct
                                   // for when the actual value > setpoint
  myPID.SetTunings(Kp, Ki, Kd);
  Serial.begin(9600); // begin serial monitor/plotter to see the effects
}
void loop()
{
  Input = map(analogRead(analogIn), 0, 1023, 0, 255); // maps A0 value to between 0 and 255
  myPID.Compute(); // compute the output using the error and the PID values
  LEDOutput = LEDOutput + Output; // use the output to determine how much to change the 
                                  // brightness of the LED by

  if(LEDOutput > 255) {  // prevent LEDOutput from being higher than 255 as this would be 
                         // interpreted wrong by the LED
    LEDOutput = 255;    
  }
 
  if(LEDOutput < 1) {    // prevent LEDOutput from being lower than 1 as this would be 
                         // interpreted wrong by the LED
    LEDOutput=1;
  }

  
  analogWrite(LEDOut, LEDOutput); // write the LEDOutput value to the LED
  Serial.print("Input = ");
  Serial.println(Input);
  //Serial.print("Setpoint = ");
  //Serial.println(Setpoint);
  //Serial.print("Output = ");
  //Serial.println(Output);
  //Serial.print("LEDOutput = ");
  //Serial.println(LEDOutput);
  delay(50);
}
