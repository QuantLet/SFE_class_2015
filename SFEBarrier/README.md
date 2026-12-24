<div style="margin: 0; padding: 0; text-align: center; border: none;">
<a href="https://quantlet.com" target="_blank" style="text-decoration: none; border: none;">
<img src="https://github.com/StefanGam/test-repo/blob/main/quantlet_design.png?raw=true" alt="Header Image" width="100%" style="margin: 0; padding: 0; display: block; border: none;" />
</a>
</div>

```
Name of Quantlet: SFEBarrier

Published in: Statistics of Financial Markets I

Description: Compare and plots two possible paths of the asset price. Once the asset price hits the barrier, the option expires worthless or becomes activated (depending upon the type of barrier option), regardless of future stock price.

Keywords: exotic-option, asset, stochastic-process, time-series, plot

See also: SFEdown-and-out

Author: Chinghsi Lee, Sai Niranjan Mohanamurali

Submitted: 2015/12/30

Input: 
- S0 : Stock''s Initial Price
- r : Interest Rate per year
- vol : Volatility per year
- b : Barrier
- c : 'Type of Barrier Option (1: Down and Out, 2: Up and Out, 3: Down and In, 4: Up and In)'
- User inputs the SFEBarrier parameters [Stock''s Initial Price, Interest Rate, Volatility, Barrier, Type of Barrier option] like [200, 0.05, 0.03, 100, 1]

Output: Plot of a Barrier Option, depending on the type chosen

Example: 
- 1: 'Down and Out Option: [200, 0.05, 0.03, 100, 1]'
- 2: 'Up and Out Option:   [200, 0.05, 0.03, 300, 2]'
- 3: 'Down and In Option:  [200, 0.05, 0.03, 125, 3]'
- 4: 'Up and In Option:    [200, 0.05, 0.03, 275, 4]'

SFE6: Wolfgang Karl Härdle, 2026/12/23. Run SFE6_Barrier.py to reproduce the transparent Chapter 33 figures. See SFE6.md for parameters, DAX data provenance, numerical benchmarks and the monitoring exercise.

```
<div align="center">
<img src="https://raw.githubusercontent.com/QuantLet/SFE_class_2015/master/SFEBarrier/Down%20and%20In.png" alt="Image" />
</div>

<div align="center">
<img src="https://raw.githubusercontent.com/QuantLet/SFE_class_2015/master/SFEBarrier/Down%20and%20Out.png" alt="Image" />
</div>

<div align="center">
<img src="https://raw.githubusercontent.com/QuantLet/SFE_class_2015/master/SFEBarrier/SFE6_QuantLet.png" alt="Image" />
</div>

<div align="center">
<img src="https://raw.githubusercontent.com/QuantLet/SFE_class_2015/master/SFEBarrier/SFEBarrier_213.png" alt="Image" />
</div>

<div align="center">
<img src="https://raw.githubusercontent.com/QuantLet/SFE_class_2015/master/SFEBarrier/SFEBarrier_214.png" alt="Image" />
</div>

<div align="center">
<img src="https://raw.githubusercontent.com/QuantLet/SFE_class_2015/master/SFEBarrier/SFEBarrier_215.png" alt="Image" />
</div>

<div align="center">
<img src="https://raw.githubusercontent.com/QuantLet/SFE_class_2015/master/SFEBarrier/SFEBarrier_216.png" alt="Image" />
</div>

<div align="center">
<img src="https://raw.githubusercontent.com/QuantLet/SFE_class_2015/master/SFEBarrier/SFEBarrier_217.png" alt="Image" />
</div>

<div align="center">
<img src="https://raw.githubusercontent.com/QuantLet/SFE_class_2015/master/SFEBarrier/SFEBarrier_218.png" alt="Image" />
</div>

<div align="center">
<img src="https://raw.githubusercontent.com/QuantLet/SFE_class_2015/master/SFEBarrier/Up%20and%20In.png" alt="Image" />
</div>

<div align="center">
<img src="https://raw.githubusercontent.com/QuantLet/SFE_class_2015/master/SFEBarrier/Up%20and%20Out.png" alt="Image" />
</div>

