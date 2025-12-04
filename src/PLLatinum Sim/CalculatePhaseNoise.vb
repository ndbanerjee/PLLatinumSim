' PLLatinum Sim - PLL Simulation and Design Tool
' Copyright © 2025 Texas Instruments Incorporated - https://www.ti.com/
' SPDX-License-Identifier: MPL-2.0
' 
' This Source Code Form is subject to the terms of the Mozilla Public
' License, v. 2.0. If a copy of the MPL was not distributed with this
' file, You can obtain one at https://mozilla.org/MPL/2.0/.

Module CalculatePhaseNoise

    Public PhaseNoiseArray As Double(,)

    Sub PhaseNoiseCalculations(ByRef Filter As LoopFilter, NoiseMetrics As PhaseNoiseMetrics, frm As TIPLLatinumForm, ByRef ImportedOSCData As ImportedNoiseData, ImportedPLLData As ImportedNoiseData, ImportedVCOData As ImportedNoiseData, NoiseComparisonTrace As ImportedNoiseData, PhaseNoiseSheet As Object)
        Dim Offset As Double, Ratio As Double, i As Long, j As Long, PLLNoiseGain As Double, VCONoiseGain As Double, Noise As Double
        Dim OSC As Double, OSC_F3 As Double, OSC_F2 As Double, OSC_Floor As Double, Total As Double
        Dim PLL As Double, PLL_FOM As Double, PLL_Flicker As Double, PLL_Frac As Double
        Dim VCO As Double, VCO_F3 As Double, VCO_F2 As Double, VCO_Floor As Double
        Dim FilterResistors As Double, Filter_R1 As Double, Filter_R2 As Double, Filter_R3 As Double, Filter_R4 As Double, VnR1 As Double, VnR2 As Double, VnR3 As Double, VnR4 As Double
        Dim AMP As Double, AMP_Vn As Double, AMP_In As Double, AMP_Bias As Double, AMP_PoleXfer As Double, VnBias As Double
        Dim OUT As Double, OUT_FLK As Double, OUT_FLR As Double, OUT_DivMult_FLR As Double
        Dim Kvco As Double ', OffsetNum As Integer
        Dim z As ComplexNumber, Z1 As ComplexNumber, Z2 As ComplexNumber, Z3 As ComplexNumber, A2 As ComplexNumber, Tmid As Double
        Dim Area As Double, w As Double
        Dim C1 As Double, C2 As Double, C3 As Double, C4 As Double, R1 As Double, R2 As Double, R3 As Double, R4 As Double

        Dim x As Double, y As Double, Ymin As Double, Ymax As Double

        ReDim PhaseNoiseArray(NoiseMetrics.NumPoints + 6, 28)

        C1 = Filter.C1
        C2 = Filter.C2
        C3 = Filter.C3
        C4 = Filter.C4
        R1 = Filter.R1
        R2 = Filter.R2
        R3 = Filter.R3
        R4 = Filter.R4
        Kvco = Filter.Kvco
        Area = 0

        Ratio = (NoiseMetrics.Fmax / NoiseMetrics.Fmin) ^ (1.0# / (NoiseMetrics.NumPoints - 1))

        '   Chart 1 Configuration
        frm.chart_PN_Primary.ChartAreas(0).AxisX.Minimum = NoiseMetrics.Fmin
        frm.chart_PN_Primary.ChartAreas(0).AxisX.Maximum = NoiseMetrics.Fmax

        If frm.RB_PN_OSC_Disable.Checked Or (Filter.Type = "0 Hz Bandwidth") Then
            frm.chart_PN_Primary.Series("OSC").IsVisibleInLegend = False
        Else
            frm.chart_PN_Primary.Series("OSC").IsVisibleInLegend = True
        End If

        If frm.RB_PN_PLL_Disable.Checked Or Filter.Type = "0 Hz Bandwidth" Then
            frm.chart_PN_Primary.Series("PLL").IsVisibleInLegend = False
        Else
            frm.chart_PN_Primary.Series("PLL").IsVisibleInLegend = True
        End If

        If frm.RB_PN_VCO_Disable.Checked Or Filter.Type = "Infinite Bandwidth" Then
            frm.chart_PN_Primary.Series("VCO").IsVisibleInLegend = False
        Else
            frm.chart_PN_Primary.Series("VCO").IsVisibleInLegend = True
        End If

        If frm.chkbox_PN_DistPath_EN.Checked Then
            frm.chart_PN_Primary.Series("Output").IsVisibleInLegend = True
        Else
            frm.chart_PN_Primary.Series("Output").IsVisibleInLegend = False
        End If

        If frm.chkbox_PN_ComparisonTrace.Checked Then
            frm.chart_PN_Primary.Series("Comparison").IsVisibleInLegend = True
        Else
            frm.chart_PN_Primary.Series("Comparison").IsVisibleInLegend = False
        End If

        If frm.chkbox_PN_Spurs_Include.Checked Then
            frm.chart_PN_Primary.Series("Spurs").IsVisibleInLegend = True
        Else
            frm.chart_PN_Primary.Series("Spurs").IsVisibleInLegend = False
        End If

        If frm.chkbox_PN_Filter_EN.Checked And (Filter.Type <> "Infinite Bandwidth") And (Filter.Type <> "0 Hz Bandwidth") And (Filter.Type <> "Brick Wall") And (Filter.Type <> "Ideal NonComponent") Then
            frm.chart_PN_Primary.Series("Filter").IsVisibleInLegend = True
        Else
            frm.chart_PN_Primary.Series("Filter").IsVisibleInLegend = False
        End If

        If frm.chkbox_PN_AMP_EN.Checked And ((Filter.Type = "Active Type A") Or (Filter.Type = "Active Type B") Or (Filter.Type = "Active Type C")) Then
            frm.chart_PN_Primary.Series("AMP").IsVisibleInLegend = True
        Else
            frm.chart_PN_Primary.Series("AMP").IsVisibleInLegend = False
        End If

        '   Phase Noise Decomposition Chart
        frm.chart_PN_Decomposition.ChartAreas(0).AxisX.Minimum = NoiseMetrics.Fmin
        frm.chart_PN_Decomposition.ChartAreas(0).AxisX.Maximum = NoiseMetrics.Fmax

        If frm.RB_PN_OSC_Metrics.Checked And (Filter.Type <> "0 Hz") Then
            If (False = frm.cmb_PN_Decomposition_Source.Items.Contains("OSC")) Then frm.cmb_PN_Decomposition_Source.Items.Add("OSC")
        ElseIf (True = frm.cmb_PN_Decomposition_Source.Items.Contains("OSC")) Then
            frm.cmb_PN_Decomposition_Source.Items.Remove("OSC")
        End If

        If frm.RB_PN_PLL_Metrics.Checked And (Filter.Type <> "0 Hz Bandwidth") Then
            If (False = frm.cmb_PN_Decomposition_Source.Items.Contains("PLL")) Then frm.cmb_PN_Decomposition_Source.Items.Add("PLL")
        ElseIf (True = frm.cmb_PN_Decomposition_Source.Items.Contains("PLL")) Then
            frm.cmb_PN_Decomposition_Source.Items.Remove("PLL")
        End If

        If frm.RB_PN_VCO_Metrics.Checked And (Filter.Type <> "Infinite Bandwidth") Then
            If (False = frm.cmb_PN_Decomposition_Source.Items.Contains("VCO")) Then frm.cmb_PN_Decomposition_Source.Items.Add("VCO")
        ElseIf (True = frm.cmb_PN_Decomposition_Source.Items.Contains("VCO")) Then
            frm.cmb_PN_Decomposition_Source.Items.Remove("VCO")
        End If

        If frm.chkbox_PN_Filter_EN.Checked And (Filter.Type <> "Brick Wall") And (Filter.Type <> "Ideal NonComponent") And (Filter.Type <> "0 Hz Bandwidth") And (Filter.Type <> "Infinite Bandwidth") Then
            If (False = frm.cmb_PN_Decomposition_Source.Items.Contains("Filter")) Then frm.cmb_PN_Decomposition_Source.Items.Add("Filter")
        ElseIf (True = frm.cmb_PN_Decomposition_Source.Items.Contains("Filter")) Then
            frm.cmb_PN_Decomposition_Source.Items.Remove("Filter")
        End If

        If frm.chkbox_PN_DistPath_EN.Checked Then
            If (False = frm.cmb_PN_Decomposition_Source.Items.Contains("Output")) Then frm.cmb_PN_Decomposition_Source.Items.Add("Output")
        ElseIf (True = frm.cmb_PN_Decomposition_Source.Items.Contains("Output")) Then
            frm.cmb_PN_Decomposition_Source.Items.Remove("Output")
        End If

        If (Filter.Type <> "Brick Wall") And (Filter.Type <> "Ideal NonComponent") And (Filter.Type <> "0 Hz Bandwidth") And (Filter.Type <> "Infinite Bandwidth") And (Filter.Type <> "Passive") And (NoiseMetrics.AMP_R + NoiseMetrics.AMP_NA + NoiseMetrics.AMP_NV > 0.00000000000001) Then
            If (False = frm.cmb_PN_Decomposition_Source.Items.Contains("AMP")) Then frm.cmb_PN_Decomposition_Source.Items.Add("AMP")
        ElseIf (True = frm.cmb_PN_Decomposition_Source.Items.Contains("AMP")) Then
            frm.cmb_PN_Decomposition_Source.Items.Remove("AMP")
        End If

        Ymax = -1000000000000.0
        Ymin = 1000000000000.0
        For i = -6 To NoiseMetrics.NumPoints - 1
            Total = 0
            If i < 0 Then
                Offset = NoiseMetrics.Offset(i + 6)
            ElseIf i = 0 Then
                Offset = NoiseMetrics.Fmin
            Else
                Offset = Offset * Ratio
            End If

            w = Offset * 2 * Math.PI
            PLLNoiseGain = ClosedLoopGain(w, Filter)
            VCONoiseGain = VCOGain(w, Filter)

            'Calculate OSC
            If frm.RB_PN_OSC_LoadData.Checked Or frm.RB_PN_OSC_UsePoints.Checked Then
                OSC_F3 = 0
                OSC_F2 = 0
                OSC_Floor = 0

                If (i < 0) Then
                    j = Math.Floor(Math.Log(Offset / NoiseMetrics.Fmin) / Math.Log(Ratio))
                    If j < 0 Then
                        Noise = ImportedOSCData.Value(0)
                    ElseIf j > NoiseMetrics.NumPoints - 1 Then
                        Noise = ImportedOSCData.Value(NoiseMetrics.NumPoints - 1)
                    Else
                        Noise = ExtrapolatePhaseNoise(Offset, NoiseMetrics.Fmin * Ratio ^ j, NoiseMetrics.Fmin * Ratio ^ (j + 1), ImportedOSCData.Value(j), ImportedOSCData.Value(j + 1))
                    End If

                    OSC = 10 ^ (Noise / 10) * (NoiseMetrics.Fpd / NoiseMetrics.Fosc) ^ 2 * PLLNoiseGain ^ 2 / NoiseMetrics.Divide ^ 2
                Else
                    OSC = 10 ^ (ImportedOSCData.Value(i) / 10) * (NoiseMetrics.Fpd / NoiseMetrics.Fosc) ^ 2 * PLLNoiseGain ^ 2 / NoiseMetrics.Divide ^ 2
                End If
            ElseIf frm.RB_PN_OSC_Metrics.Checked = True Then
                OSC_F3 = 10 ^ (NoiseMetrics.OSC_F3 / 10) * (NoiseMetrics.Fosc / 1000000000.0) ^ 2 * (1000000.0# / Offset) ^ 3 * (NoiseMetrics.Fpd / NoiseMetrics.Fosc) ^ 2 * PLLNoiseGain ^ 2 / NoiseMetrics.Divide ^ 2
                OSC_F2 = 10 ^ (NoiseMetrics.OSC_F2 / 10) * (NoiseMetrics.Fosc / 1000000000.0) ^ 2 * (1000000.0# / Offset) ^ 2 * (NoiseMetrics.Fpd / NoiseMetrics.Fosc) ^ 2 * PLLNoiseGain ^ 2 / NoiseMetrics.Divide ^ 2
                OSC_Floor = 10 ^ (NoiseMetrics.OSC_Floor / 10) * (NoiseMetrics.Fosc / 1000000000.0) ^ 2 * (NoiseMetrics.Fpd / NoiseMetrics.Fosc) ^ 2 * PLLNoiseGain ^ 2 / NoiseMetrics.Divide ^ 2
                OSC = OSC_F3 + OSC_F2 + OSC_Floor

            Else
                OSC = 0
                OSC_F3 = 0
                OSC_F2 = 0
                OSC_Floor = 0

            End If

            'Calculate PLL Noise Intrinsic
            If frm.RB_PN_PLL_LoadData.Checked Or frm.rb_PN_PLL_UsePoints.Checked Then
                PLL_Flicker = 0
                PLL_FOM = 0
                PLL_Frac = 0
                If (i < 0) Then
                    '   Make j the closest offset for this
                    j = (Math.Log(Offset / NoiseMetrics.Fmin) / Math.Log(Ratio))
                    If j < 0 Then j = 0
                    If j > NoiseMetrics.NumPoints - 1 Then j = NoiseMetrics.NumPoints - 1
                    PLL = 10 ^ (ImportedPLLData.Value(j) / 10) * PLLNoiseGain ^ 2 / Filter.N ^ 2 / NoiseMetrics.Divide ^ 2
                Else
                    PLL = 10 ^ (ImportedPLLData.Value(i) / 10) * PLLNoiseGain ^ 2 / Filter.N ^ 2 / NoiseMetrics.Divide ^ 2
                End If
                PLL = PLL * (NoiseMetrics.Fvco / ImportedPLLData.Frequency) ^ 2
            ElseIf frm.RB_PN_PLL_Metrics.Checked = True Then
                PLL_Flicker = 10 ^ (NoiseMetrics.PLL_Flicker / 10) * (10000.0# / Offset) * (NoiseMetrics.Fvco / 1000000000.0#) ^ 2 * PLLNoiseGain ^ 2 / Filter.N ^ 2 / NoiseMetrics.Divide ^ 2
                ' PLL_Flicker = 10 ^ (NoiseMetrics.PLL_Flicker / 10) * (10000.0# / Offset) * (NoiseMetrics.Fpd * Filter.N / 1000000000.0#) ^ 2 * PLLNoiseGain ^ 2 / Filter.N ^ 2 / NoiseMetrics.Divide ^ 2 * NoiseMetrics.VCOMult ^ 2
                PLL_FOM = 10 ^ (NoiseMetrics.PLL_FOM / 10) * NoiseMetrics.Fpd * PLLNoiseGain ^ 2 / NoiseMetrics.Divide ^ 2
                If NoiseMetrics.Order = 0 Then
                    PLL_Frac = 0
                ElseIf NoiseMetrics.Order = 1 Then
                    PLL_Frac = 10 ^ (NoiseMetrics.PLL_Frac / 10)
                Else
                    PLL_Frac = (2 * Math.PI) ^ 2 * (2 * Math.Sin(Math.PI * Offset / NoiseMetrics.Fpd)) ^ (2 * (NoiseMetrics.Order - 1)) / (12 * NoiseMetrics.Fpd) + 10 ^ (NoiseMetrics.PLL_Frac / 10)
                End If
                PLL_Frac = PLL_Frac * NoiseMetrics.Dither * PLLNoiseGain ^ 2 / Filter.N ^ 2 / NoiseMetrics.Divide ^ 2
                PLL = PLL_Flicker + PLL_FOM + PLL_Frac
            Else
                PLL = 0
                PLL_Flicker = 0
                PLL_FOM = 0
                PLL_Frac = 0
            End If

            'Calculate VCO Noise Intrinsic
            If frm.RB_PN_VCO_LoadData.Checked Or frm.rb_PN_VCO_UsePoints.Checked Then
                VCO_F3 = 0
                VCO_F2 = 0
                VCO_Floor = 0
                If (i < 0) Then
                    '   Make j the closest offset for this
                    j = (Math.Log(Offset / NoiseMetrics.Fmin) / Math.Log(Ratio))
                    If j < 0 Then j = 0
                    If j > NoiseMetrics.NumPoints - 1 Then j = NoiseMetrics.NumPoints - 1
                    VCO = 10 ^ (ImportedVCOData.Value(j) / 10) * VCONoiseGain ^ 2 / NoiseMetrics.Divide ^ 2
                Else
                    VCO = 10 ^ (ImportedVCOData.Value(i) / 10) * VCONoiseGain ^ 2 / NoiseMetrics.Divide ^ 2
                End If
                VCO = VCO * (NoiseMetrics.Fvco / ImportedVCOData.Frequency) ^ 2
            ElseIf frm.RB_PN_VCO_Metrics.Checked = True Then
                VCO_F3 = 10 ^ (NoiseMetrics.VCO_F3 / 10) * (1000000.0# / Offset) ^ 3 * (NoiseMetrics.Fvco / 1000000000.0#) ^ 2 * VCONoiseGain ^ 2 / NoiseMetrics.Divide ^ 2
                VCO_F2 = 10 ^ (NoiseMetrics.VCO_F2 / 10) * (1000000.0# / Offset) ^ 2 * (NoiseMetrics.Fvco / 1000000000.0#) ^ 2 * VCONoiseGain ^ 2 / NoiseMetrics.Divide ^ 2
                VCO_Floor = 10 ^ (NoiseMetrics.VCO_FLR / 10) * (NoiseMetrics.Fvco / 1000000000.0#) * VCONoiseGain ^ 2 / NoiseMetrics.Divide
                '   Note that noise floor is only scaled 10*log as the noise is uncorrelated.  Verified this with LMX2820 and LMX2594

                VCO = VCO_F3 + VCO_F2 + VCO_Floor
            Else
                VCO = 0
                VCO_F3 = 0
                VCO_F2 = 0
                VCO_Floor = 0
            End If

            '   Calculate Output and Divider Noise
            OUT_FLK = 10 ^ (NoiseMetrics.OUT_FLK / 10) * (10000.0 / Offset)
            OUT_FLR = 10 ^ (NoiseMetrics.OUT_FLR / 10)
            OUT_DivMult_FLR = 10 ^ (NoiseMetrics.OUT_DivMult_FLR / 10)
            OUT = OUT_FLK + OUT_FLR + OUT_DivMult_FLR


            '   Calculate Resistor Noises.  Start with transfer Function for 3rd and 4th Pole
            If Filter.Type = "Passive" Or Filter.Type = "Active Type A" Or Filter.Type = "Active Type B" Or Filter.Type = "Active Type C" Then

                VnR1 = Math.Sqrt(4 * 300 * 1.3066 * 10 ^ (-23) * R1)
                VnR2 = Math.Sqrt(4 * 300 * 1.3066 * 10 ^ (-23) * R2)
                VnR3 = Math.Sqrt(4 * 300 * 1.3066 * 10 ^ (-23) * R3)
                VnR4 = Math.Sqrt(4 * 300 * 1.3066 * 10 ^ (-23) * R4)

                If Filter.Type = "Active Type A" Or Filter.Type = "Active Type B" Or Filter.Type = "Active Type C" Then
                    AMP_PoleXfer = 1.0# / Math.Sqrt((1 - C3 * C4 * R3 * R4 * w ^ 2) ^ 2 + (w * (C3 * R3 + C4 * R4 + R3 * C4)) ^ 2)
                    VnBias = Math.Sqrt(4 * 300 * 1.3066 * 10 ^ (-23) * NoiseMetrics.AMP_R)

                    If (Filter.R3 > 0.000001) And (Filter.C3 > 0.000000000000001) Then
                        '   R3 Noise
                        '   Z  = (1.0+s*C4*R4)/(s*C3+s*C4+s*s*C3*C4*R4);
                        '   T  = abs( (Z/(R3+Z)) /(1.0+s*C4*R4) )/abs(1.0+G/N);
                        Z2.real = 1
                        Z2.imag = w * C4 * R4

                        z.real = -w ^ 2 * C3 * C4 * R4
                        z.imag = w * (C3 + C4)

                        Z3 = CDiv(Z2, z)

                        z.real = R3 + z.real
                        z.imag = Z3.imag

                        Z2.real = 1
                        Z2.imag = w * C4 * R4

                        Filter_R3 = VnR3 * CAbs(CDiv(CDiv(Z3, z), Z2))
                    Else
                        Filter_R3 = 0
                    End If

                    If Filter.R4 > 0.0000001 Then
                        '   R4 Noise
                        '      Z = R4 + R3/(1.0+s*C3*R3);
                        '      T  = abs(1.0/(1.0+s*C4*Z))/abs(1.0+G/N);

                        Z2.real = R3
                        Z2.imag = 0

                        z.real = 1
                        z.imag = w * C3 * R3

                        Z3 = CDiv(Z2, z)
                        Z3.real = Z3.real + R4

                        z.real = 1 - w * C4 * Z3.imag
                        z.imag = w * C4 * Z3.real

                        Filter_R4 = VnR4 * CAbs(CInv(z))
                    Else
                        Filter_R4 = 0
                    End If

                    '   Active Filter
                    '   Calculate Transfer Function due to R3,C3, R4, and C4
                    '  1/(1+s*(C3*R3+C4*R4+R3*C4)+s^2*C3*C4*R3*R4      )

                    If Filter.Type = "Active Type A" Then
                        Filter_R1 = VnR1 * (C1 / C2) * Math.Sqrt(1 + (w * C2 * R2) ^ 2) / Math.Sqrt(1 + (w * C1 * R1) ^ 2) * AMP_PoleXfer
                        Filter_R2 = VnR2 * AMP_PoleXfer
                    Else
                        Filter_R1 = 0
                        Filter_R2 = VnR2 * C2 / Math.Sqrt((C1 + C2) ^ 2 + (w * R2 * C2 * C1) ^ 2) * AMP_PoleXfer
                    End If

                    Filter_R1 = (VCONoiseGain * Filter_R1 * Kvco / Offset) ^ 2 / 2
                    Filter_R2 = (VCONoiseGain * Filter_R2 * Kvco / Offset) ^ 2 / 2
                    Filter_R3 = (VCONoiseGain * Filter_R3 * Kvco / Offset) ^ 2 / 2
                    Filter_R4 = (VCONoiseGain * Filter_R4 * Kvco / Offset) ^ 2 / 2
                Else
                    '   Passive Filter
                    Filter_R1 = 0

                    '   Tmid = 1/(1 + s*(C3*R3+C4*R4+C4*R3)+s^2*C3*C4*R3*R4 )
                    Z3.real = 1 - w ^ 2 * C3 * C4 * R3 * R4
                    Z3.imag = w * (C3 * R3 + C4 * R4 + C4 * R3)

                    Tmid = CAbs(CInv(Z3))


                    '   Z1 = (1.0+s*C2*R2)/(s*(C1+C2) + s*s*C1*C2*R2)
                    Z3.real = 1
                    Z3.imag = w * C2 * R2

                    z.real = -w ^ 2 * C1 * C2 * R2
                    z.imag = w * (C1 + C2)

                    Z1 = CDiv(Z3, z)


                    '   R2 Noise
                    '   A2 = Admittance = [s*(C3+C4)+s^2*C3*C4*R4/ (1+s*(C3*R3+C4*R4+R3*C4) + s^2*C3*C4*R3*R4 )
                    Z3.real = -w ^ 2 * C3 * C4 * R4
                    Z3.imag = w * (C3 + C4)

                    z.real = 1 - w ^ 2 * C3 * C4 * R3 * R4
                    z.imag = C3 * R3 + C4 * R4 + R3 * C4

                    A2 = CDiv(Z3, z)


                    '   Tr2=Tmid*C2*s / (A2 + s(R2*C2*A2 + C1+C2)+s^2*C1*C2*R2
                    Z3.real = 0
                    Z3.imag = w * C2

                    z.real = A2.real - A2.imag * w * R2 * C2 - w ^ 2 * C1 * C2 * R2
                    z.imag = A2.imag + w * (A2.real * R2 * C2 + C1 + C2)

                    Filter_R2 = VnR2 * Tmid * CAbs(CDiv(Z3, z))
                    Filter_R2 = (VCONoiseGain * Filter_R2 * Kvco / Offset) ^ 2 / 2

                    If R3 < 0.5 Or (C3 < 0.000000000000001) Then
                        Filter_R3 = 0
                    Else
                        '   Tr3 = Tmid / (1 + A2*Z1)

                        z.real = 1
                        z.imag = 0

                        Z3 = CMult(Z1, A2)
                        Z3.real = Z3.real + 1



                        Filter_R3 = VnR3 * Tmid * CAbs(CDiv(z, Z3))
                        Filter_R3 = (VCONoiseGain * Filter_R3 * Kvco / Offset) ^ 2 / 2

                    End If

                    If R4 < 0.5 Or C4 < 0.000000000000001 Then
                        Filter_R4 = 0
                    Else
                        '   R4 Noise
                        '   Tr4 = (1+s*C3*(R3+z1) )  / (1 + s*[(C3+C4)*(R3+Z1)+C4*R4] + s^2*C3*C4*R4*(R3+Z1)

                        '   Tackle 1st and lat terms of denominator
                        Z3.real = 1 - w ^ 2 * C3 * C4 * R4 * (R3 + Z1.real)
                        Z3.imag = -w ^ 2 * C3 * C4 * R4 * Z1.imag

                        '   Middle denominator Term
                        z.real = -w * (C3 + C4) * Z1.imag
                        z.imag = w * (C3 + C4) * (R3 + Z1.real) + w * C4 * R4

                        '   Add for full denominator
                        z.real = Z3.real + z.real
                        z.imag = Z3.imag + z.imag

                        '   Now do numerator
                        Z3.real = 1 - w * C3 * Z1.imag
                        Z3.imag = w * C3 * R3 + w * C3 * Z1.real

                        '   Final Expression
                        Filter_R4 = VnR4 * CAbs(CDiv(Z3, z))
                        Filter_R4 = (VCONoiseGain * Filter_R4 * Kvco / Offset) ^ 2 / 2

                        '//      R4 Noise

                        '    {
                        '       Z1 = (1.0+s*C2*R2)/(s*(C1+C2) + s*s*C1*C2*R2);
                        '      Z = R4 + (R3+Z1)/(1.0+s*C3*R3+s*C3*Z1);
                        '       T  = abs(1.0/(1.0+s*C4*Z))/abs(1.0+G/N);
                        '       R4noise = 20*convert2db(sqrt(2.0)*R4noise*T*Kvco/(2*f) );
                        '   }

                    End If
                End If



                '   Scale by the VCO Multiplier and divider
                Filter_R1 = Filter_R1 / NoiseMetrics.Divide ^ 2
                Filter_R2 = Filter_R2 / NoiseMetrics.Divide ^ 2
                Filter_R3 = Filter_R3 / NoiseMetrics.Divide ^ 2
                Filter_R4 = Filter_R4 / NoiseMetrics.Divide ^ 2


            Else
                '   Not a valid filter (brickwall, infinite bw, ...)
                Filter_R1 = 0
                Filter_R2 = 0
                Filter_R3 = 0
                Filter_R4 = 0
            End If ' Filter.Type is Passive or Active

            If (True = frm.chkbox_PN_Filter_EN.Checked) Then
                FilterResistors = Filter_R1 + Filter_R2 + Filter_R3 + Filter_R4
            Else
                FilterResistors = 0
            End If

            '   Do Op Amp Noises

            If NoiseMetrics.AMP_EN = 0 Or Filter.Type = "Passive" Or Filter.Type = "0 Hz Bandwidth" Or Filter.Type = "Infinite Bandwidth" Or Filter.Type = "Brick Wall" Or Filter.Type = "Ideal NonComponent" Then
                AMP = 0
                AMP_Bias = 0
                AMP_Vn = 0
                AMP_In = 0
            Else
                AMP_Bias = VnBias / Math.Sqrt(1 + (w * NoiseMetrics.AMP_R * NoiseMetrics.AMP_C)) * AMP_PoleXfer
                AMP_Bias = (VCONoiseGain * AMP_Bias * Kvco / Offset) ^ 2 / 2 / NoiseMetrics.Divide ^ 2

                If Filter.Type = "Active Type A" Then
                    Z1.real = 1
                    Z1.imag = R1 * C1 * w

                    Z2.real = R2
                    Z2.imag = 1.0# / (w * C2)

                    Z3.real = 1 + C1 / C2
                    Z3.imag = w * C1 * (R1 + R2)

                    AMP_Vn = NoiseMetrics.AMP_NV * (1.0# + C1 / C2 * Math.Sqrt(1.0# + (w * C2 * R2) ^ 2) / Math.Sqrt(1.0# + (w * C1 * R1) ^ 2)) * AMP_PoleXfer

                    AMP_In = NoiseMetrics.AMP_NA * CAbs(Z2) * CAbs(Z1) / CAbs(Z3) * AMP_PoleXfer

                ElseIf Filter.Type = "Active Type B" Then
                    Z1.real = R2 * C2 / (C1 + C2) / w
                    Z1.imag = -1.0# / (C1 + C2) / w

                    Z3.real = 1
                    Z3.imag = R2 * C2 * C1 / (C1 + C2)

                    Z2 = CDiv(Z1, Z3)

                    AMP_Vn = NoiseMetrics.AMP_NV * AMP_PoleXfer
                    AMP_In = NoiseMetrics.AMP_NA * CAbs(Z2) * AMP_PoleXfer

                ElseIf Filter.Type = "Active Type C" Then
                    '   Note formulas are simplified, since I need actual Rb and Ra values to calculate.
                    Z1.real = R2 * C2 / (C1 + C2) / w
                    Z1.imag = -1.0# / (C1 + C2) / w

                    Z3.real = 1
                    Z3.imag = R2 * C2 * C1 / (C1 + C2)

                    Z2 = CDiv(Z1, Z3)

                    AMP_Vn = NoiseMetrics.AMP_NV * Filter.AmpGain * AMP_PoleXfer
                    AMP_In = NoiseMetrics.AMP_NA * CAbs(Z2) * AMP_PoleXfer * Filter.AmpGain
                End If

                AMP_Vn = (VCONoiseGain * AMP_Vn * Kvco / Offset) ^ 2 / 2 / NoiseMetrics.Divide ^ 2
                AMP_In = (VCONoiseGain * AMP_In * Kvco / Offset) ^ 2 / 2 / NoiseMetrics.Divide ^ 2
                AMP = AMP_Vn + AMP_In + AMP_Bias


            End If

            '   Do Total Noise
            Total = OSC + PLL + VCO + FilterResistors + AMP + OUT


            If (i < NoiseMetrics.NumPoints) And (i > -1) Then
                '   Sum up area for jitter calculation
                If Offset > NoiseMetrics.IntLimitLow And Offset < NoiseMetrics.IntLimitHigh Then
                    Area = Area + Total * (Ratio - 1) * Offset

                End If
            End If

            If i > -1 Then
                '  *** Fix Offset, usually offset/1000
                x = Offset

                y = Convert2dB(Total)
                frm.chart_PN_Primary.Series("Total").Points.AddXY(x, y)
                If (y > -500) Then
                    If y > Ymax Then Ymax = y
                    If y < Ymin Then Ymin = y
                End If

                y = Convert2dB(OSC)
                If (y > -500) Then
                    frm.chart_PN_Primary.Series("OSC").Points.AddXY(x, y)
                    If y > Ymax Then Ymax = y
                    If y < Ymin Then Ymin = y
                End If

                y = Convert2dB(PLL)
                If (y > -500) Then
                    frm.chart_PN_Primary.Series("PLL").Points.AddXY(x, y)
                    If y > Ymax Then Ymax = y
                    If y < Ymin Then Ymin = y
                End If

                y = Convert2dB(VCO)
                If (y > -500) Then
                    frm.chart_PN_Primary.Series("VCO").Points.AddXY(x, y)
                    If y > Ymax Then Ymax = y
                    If y < Ymin Then Ymin = y
                End If

                y = Convert2dB(FilterResistors)
                If (y > -500) Then
                    frm.chart_PN_Primary.Series("Filter").Points.AddXY(x, y)
                    If y > Ymax Then Ymax = y
                    If y < Ymin Then Ymin = y
                End If

                y = Convert2dB(OUT)
                If (y > -500) Then
                    frm.chart_PN_Primary.Series("Output").Points.AddXY(x, y)
                    If y > Ymax Then Ymax = y
                    If y < Ymin Then Ymin = y
                End If

                If frm.cmb_FD_FilterType.SelectedIndex = 1 Then
                    y = Convert2dB(AMP)
                    If (y > -500) Then
                        frm.chart_PN_Primary.Series("AMP").Points.AddXY(x, y)
                        If y > Ymax Then Ymax = y
                        If y < Ymin Then Ymin = y
                    End If
                End If
                PhaseNoiseArray(i + 6, 0) = Offset
            Else
                If i = -6 Then
                    frm.txtbox_PN_Noise1.Text = Convert2dB(Total).ToString("####.#")
                ElseIf i = -5 Then
                    frm.txtbox_PN_Noise2.Text = Convert2dB(Total).ToString("####.#")
                ElseIf i = -4 Then
                    frm.txtbox_PN_Noise3.Text = Convert2dB(Total).ToString("####.#")
                ElseIf i = -3 Then
                    frm.txtbox_PN_Noise4.Text = Convert2dB(Total).ToString("####.#")
                ElseIf i = -2 Then
                    frm.txtbox_PN_Noise5.Text = Convert2dB(Total).ToString("####.#")
                ElseIf i = -1 Then
                    frm.txtbox_PN_Noise6.Text = Convert2dB(Total).ToString("####.#")
                End If

                frm.chart_PN_Primary.Series("Markers").Points.AddXY(Offset, Convert2dB(Total))

                PhaseNoiseArray(i + 6, 0) = Offset / 1000
            End If


            PhaseNoiseArray(i + 6, 1) = Convert2dB(Total)
            PhaseNoiseArray(i + 6, 2) = Convert2dB(OSC)
            PhaseNoiseArray(i + 6, 3) = Convert2dB(PLL)
            PhaseNoiseArray(i + 6, 4) = Convert2dB(VCO)
            PhaseNoiseArray(i + 6, 5) = Convert2dB(FilterResistors)
            PhaseNoiseArray(i + 6, 6) = Convert2dB(OUT)
            PhaseNoiseArray(i + 6, 7) = Convert2dB(AMP)
            PhaseNoiseArray(i + 6, 8) = Convert2dB(OSC_F3)
            PhaseNoiseArray(i + 6, 9) = Convert2dB(OSC_F2)
            PhaseNoiseArray(i + 6, 10) = Convert2dB(OSC_Floor)
            PhaseNoiseArray(i + 6, 11) = Convert2dB(PLL_Flicker)
            PhaseNoiseArray(i + 6, 12) = Convert2dB(PLL_FOM)
            PhaseNoiseArray(i + 6, 13) = Convert2dB(PLL_Frac)
            PhaseNoiseArray(i + 6, 14) = Convert2dB(VCO_F3)
            PhaseNoiseArray(i + 6, 15) = Convert2dB(VCO_F2)
            PhaseNoiseArray(i + 6, 16) = Convert2dB(VCO_Floor)
            PhaseNoiseArray(i + 6, 17) = Convert2dB(Filter_R1)
            PhaseNoiseArray(i + 6, 18) = Convert2dB(Filter_R2)
            PhaseNoiseArray(i + 6, 19) = Convert2dB(Filter_R3)
            PhaseNoiseArray(i + 6, 20) = Convert2dB(Filter_R4)
            PhaseNoiseArray(i + 6, 21) = Convert2dB(OUT_FLK)
            PhaseNoiseArray(i + 6, 22) = Convert2dB(OUT_FLR)
            PhaseNoiseArray(i + 6, 23) = Convert2dB(OUT_DivMult_FLR)
            PhaseNoiseArray(i + 6, 24) = Convert2dB(AMP_Vn)
            PhaseNoiseArray(i + 6, 25) = Convert2dB(AMP_In)
            PhaseNoiseArray(i + 6, 26) = Convert2dB(AMP_Bias)

            If frm.chkbox_PN_ComparisonTrace.Checked And (i > 0) Then
                PhaseNoiseArray(i + 6, 27) = NoiseComparisonTrace.Value(i)
            Else
                PhaseNoiseArray(i + 6, 27) = -1000
            End If
        Next i

        NoiseMetrics.Area = 2 * Area

        If frm.chkbox_PN_Spurs_Include.Checked Then
            NoiseMetrics.Area = NoiseMetrics.Area + Convert.ToDouble(frm.txtbox_SP_SpurArea.Text)
            If (Ymax < CDbl(frm.txtbox_SP_Ymax.Text)) Then Ymax = CDbl(frm.txtbox_SP_Ymax.Text)
        Else
            NoiseMetrics.Area = NoiseMetrics.Area
        End If

        If frm.chkbox_PN_Autoscale.Checked Then
            Ymin = 10 * Math.Floor((Ymin - 6) / 10)
            Ymax = 10 * Math.Ceiling((Ymax + 6) / 10)


            If Ymin < -200 Then Ymin = -200
            frm.txtbox_PN_Ymin.Text = Ymin
            frm.txtbox_PN_Ymax.Text = Ymax


        Else
            Ymin = CInt(frm.txtbox_PN_Ymin.Text)
            Ymax = CInt(frm.txtbox_PN_Ymax.Text)
        End If

        frm.chart_PN_Primary.ChartAreas(0).AxisY.Minimum = Ymin
        frm.chart_PN_Primary.ChartAreas(0).AxisY.Maximum = Ymax
        frm.chart_PN_Decomposition.ChartAreas(0).AxisY.Minimum = Ymin
        frm.chart_PN_Decomposition.ChartAreas(0).AxisY.Maximum = Ymax

        frm.txtbox_PN_NoiseFloor.Text = Convert2dB(NoiseMetrics.Area / (2 * (NoiseMetrics.IntLimitHigh - NoiseMetrics.IntLimitLow))).ToString("####.#")
        frm.txtbox_PN_TotalNoiseArea.Text = (NoiseMetrics.Area).ToString("0.###e0")
        frm.txtbox_PN_RMSJitter.Text = 1.0E+15 * (Math.Sqrt(NoiseMetrics.Area) * NoiseMetrics.Divide / (2 * Math.PI * NoiseMetrics.Fvco)).ToString("0.###e0")

        frm.txtbox_PN_RMSPhaseError.Text = (180 / Math.PI * Math.Sqrt(NoiseMetrics.Area)).ToString("0.###")
        frm.txtbox_PN_EVM.Text = (100 * (Convert.ToDouble(frm.txtbox_PN_RMSPhaseError.Text) * Math.PI) / 180).ToString("##.###")
        frm.txtbox_PN_SNR.Text = Convert2dB(NoiseMetrics.Area).ToString("####.#")
    End Sub


    Sub PhaseNoiseCalculations_Buffer(ByRef Filter As LoopFilter, NoiseMetrics As PhaseNoiseMetrics, frm As TIPLLatinumForm, ByRef ImportedOSCData As ImportedNoiseData, ImportedPLLData As ImportedNoiseData, ImportedVCOData As ImportedNoiseData, NoiseComparisonTrace As ImportedNoiseData, PhaseNoiseSheet As Object)
        Dim Offset As Double, Ratio As Double, i As Long, j As Long
        Dim OSC As Double, OSC_F3 As Double, OSC_F2 As Double, OSC_Floor As Double, Total As Double, Noise As Double
        Dim OUT As Double, OUT_FLK As Double, OUT_FLR As Double, OUT_DivMult_FLR As Double
        Dim Area As Double, w As Double

        Dim x As Double, y As Double, Ymin As Double, Ymax As Double

        ReDim PhaseNoiseArray(NoiseMetrics.NumPoints + 6, 28)


        Area = 0

        Ratio = (NoiseMetrics.Fmax / NoiseMetrics.Fmin) ^ (1.0# / (NoiseMetrics.NumPoints - 1))

        '   Chart 1 Configuration
        frm.chart_PN_Primary.ChartAreas(0).AxisX.Minimum = NoiseMetrics.Fmin
        frm.chart_PN_Primary.ChartAreas(0).AxisX.Maximum = NoiseMetrics.Fmax
        frm.chart_PN_Primary.Series("OSC").IsVisibleInLegend = True
        frm.chart_PN_Primary.Series("PLL").IsVisibleInLegend = False
        frm.chart_PN_Primary.Series("Spurs").IsVisibleInLegend = False
        frm.chart_PN_Primary.Series("VCO").IsVisibleInLegend = False
        frm.chart_PN_Primary.Series("Output").IsVisibleInLegend = True
        frm.chart_PN_Primary.Series("Filter").IsVisibleInLegend = False
        frm.chart_PN_Primary.Series("AMP").IsVisibleInLegend = False


        If frm.chkbox_PN_ComparisonTrace.Checked Then
            frm.chart_PN_Primary.Series("Comparison").IsVisibleInLegend = True
        Else
            frm.chart_PN_Primary.Series("Comparison").IsVisibleInLegend = False
        End If


        '   Phase Noise Decomposition Chart
        frm.chart_PN_Decomposition.ChartAreas(0).AxisX.Minimum = NoiseMetrics.Fmin
        frm.chart_PN_Decomposition.ChartAreas(0).AxisX.Maximum = NoiseMetrics.Fmax

        If frm.RB_PN_OSC_Metrics.Checked And (Filter.Type <> "0 Hz") Then
            If (False = frm.cmb_PN_Decomposition_Source.Items.Contains("OSC")) Then frm.cmb_PN_Decomposition_Source.Items.Add("OSC")
        ElseIf (True = frm.cmb_PN_Decomposition_Source.Items.Contains("OSC")) Then
            frm.cmb_PN_Decomposition_Source.Items.Remove("OSC")
        End If

        If frm.chkbox_PN_DistPath_EN.Checked Then
            If (False = frm.cmb_PN_Decomposition_Source.Items.Contains("Output")) Then frm.cmb_PN_Decomposition_Source.Items.Add("Output")
        ElseIf (True = frm.cmb_PN_Decomposition_Source.Items.Contains("Output")) Then
            frm.cmb_PN_Decomposition_Source.Items.Remove("Output")
        End If

        frm.cmb_PN_Decomposition_Source.Items.Remove("PLL")
        frm.cmb_PN_Decomposition_Source.Items.Remove("VCO")
        frm.cmb_PN_Decomposition_Source.Items.Remove("Filter")
        frm.cmb_PN_Decomposition_Source.Items.Remove("AMP")

        Ymax = -1000000000000.0
        Ymin = 1000000000000.0
        For i = -6 To NoiseMetrics.NumPoints - 1
            Total = 0
            If i < 0 Then
                Offset = NoiseMetrics.Offset(i + 6)
            ElseIf i = 0 Then
                Offset = NoiseMetrics.Fmin
            Else
                Offset = Offset * Ratio
            End If

            w = Offset * 2 * Math.PI

            'Calculate OSC
            If frm.RB_PN_OSC_LoadData.Checked Or frm.RB_PN_OSC_UsePoints.Checked Then
                OSC_F3 = 0
                OSC_F2 = 0
                OSC_Floor = 0
                If (i < 0) Then
                    j = Math.Floor(Math.Log(Offset / NoiseMetrics.Fmin) / Math.Log(Ratio))
                    If j < 0 Then
                        Noise = ImportedOSCData.Value(0)
                    ElseIf j > NoiseMetrics.NumPoints - 1 Then
                        Noise = ImportedOSCData.Value(NoiseMetrics.NumPoints - 1)
                    Else
                        Noise = ExtrapolatePhaseNoise(Offset, NoiseMetrics.Fmin * Ratio ^ j, NoiseMetrics.Fmin * Ratio ^ (j + 1), ImportedOSCData.Value(j), ImportedOSCData.Value(j + 1))
                    End If
                    OSC = 10 ^ (Noise / 10) / NoiseMetrics.Divide ^ 2
                Else
                    OSC = 10 ^ (ImportedOSCData.Value(i) / 10) / NoiseMetrics.Divide ^ 2
                End If
            ElseIf frm.RB_PN_OSC_Metrics.Checked = True Then
                OSC_F3 = 10 ^ (NoiseMetrics.OSC_F3 / 10) * (NoiseMetrics.Fosc / 1000000000.0) ^ 2 * (1000000.0# / Offset) ^ 3 / NoiseMetrics.Divide ^ 2
                OSC_F2 = 10 ^ (NoiseMetrics.OSC_F2 / 10) * (NoiseMetrics.Fosc / 1000000000.0) ^ 2 * (1000000.0# / Offset) ^ 2 / NoiseMetrics.Divide ^ 2
                OSC_Floor = 10 ^ (NoiseMetrics.OSC_Floor / 10) * (NoiseMetrics.Fosc / 1000000000.0) ^ 2 / NoiseMetrics.Divide ^ 2
                OSC = OSC_F3 + OSC_F2 + OSC_Floor

            Else
                OSC = 0
                OSC_F3 = 0
                OSC_F2 = 0
                OSC_Floor = 0

            End If


            '   Calculate Output and Divider Noise
            OUT_FLK = 10 ^ (NoiseMetrics.OUT_FLK / 10) * (10000.0 / Offset)
            OUT_FLR = 10 ^ (NoiseMetrics.OUT_FLR / 10)
            OUT_DivMult_FLR = 10 ^ (NoiseMetrics.OUT_DivMult_FLR / 10)
            OUT = OUT_FLK + OUT_FLR + OUT_DivMult_FLR


            '   Do Total Noise
            Total = OSC + OUT

            If (i < NoiseMetrics.NumPoints) And (i > -1) Then
                '   Sum up area for jitter calculation
                If Offset > NoiseMetrics.IntLimitLow And Offset < NoiseMetrics.IntLimitHigh Then
                    Area = Area + Total * (Ratio - 1) * Offset
                End If
            End If

            If i > -1 Then
                '  *** Fix Offset, usually offset/1000
                x = Offset

                y = Convert2dB(Total)
                frm.chart_PN_Primary.Series("Total").Points.AddXY(x, y)
                If (y > -500) Then
                    If y > Ymax Then Ymax = y
                    If y < Ymin Then Ymin = y
                End If

                y = Convert2dB(OSC)
                If (y > -500) Then
                    frm.chart_PN_Primary.Series("OSC").Points.AddXY(x, y)
                    If y > Ymax Then Ymax = y
                    If y < Ymin Then Ymin = y
                End If

                y = Convert2dB(OUT)
                If (y > -500) Then
                    frm.chart_PN_Primary.Series("Output").Points.AddXY(x, y)
                    If y > Ymax Then Ymax = y
                    If y < Ymin Then Ymin = y
                End If
                PhaseNoiseArray(i + 6, 0) = Offset
            Else

                If i = -6 Then
                    frm.txtbox_PN_Noise1.Text = Convert2dB(Total).ToString("####.#")
                ElseIf i = -5 Then
                    frm.txtbox_PN_Noise2.Text = Convert2dB(Total).ToString("####.#")
                ElseIf i = -4 Then
                    frm.txtbox_PN_Noise3.Text = Convert2dB(Total).ToString("####.#")
                ElseIf i = -3 Then
                    frm.txtbox_PN_Noise4.Text = Convert2dB(Total).ToString("####.#")
                ElseIf i = -2 Then
                    frm.txtbox_PN_Noise5.Text = Convert2dB(Total).ToString("####.#")
                ElseIf i = -1 Then
                    frm.txtbox_PN_Noise6.Text = Convert2dB(Total).ToString("####.#")
                End If

                frm.chart_PN_Primary.Series("Markers").Points.AddXY(Offset, Convert2dB(Total))

                PhaseNoiseArray(i + 6, 0) = Offset / 1000
            End If


            PhaseNoiseArray(i + 6, 1) = Convert2dB(Total)
            PhaseNoiseArray(i + 6, 2) = Convert2dB(OSC)
            PhaseNoiseArray(i + 6, 3) = -1000
            PhaseNoiseArray(i + 6, 4) = -1000
            PhaseNoiseArray(i + 6, 5) = -1000
            PhaseNoiseArray(i + 6, 6) = Convert2dB(OUT)
            PhaseNoiseArray(i + 6, 7) = -1000
            PhaseNoiseArray(i + 6, 8) = Convert2dB(OSC_F3)
            PhaseNoiseArray(i + 6, 9) = Convert2dB(OSC_F2)
            PhaseNoiseArray(i + 6, 10) = Convert2dB(OSC_Floor)
            PhaseNoiseArray(i + 6, 11) = -1000
            PhaseNoiseArray(i + 6, 12) = -1000
            PhaseNoiseArray(i + 6, 13) = -1000
            PhaseNoiseArray(i + 6, 14) = -1000
            PhaseNoiseArray(i + 6, 15) = -1000
            PhaseNoiseArray(i + 6, 16) = -1000
            PhaseNoiseArray(i + 6, 17) = -1000
            PhaseNoiseArray(i + 6, 18) = -1000
            PhaseNoiseArray(i + 6, 19) = -1000
            PhaseNoiseArray(i + 6, 20) = -1000
            PhaseNoiseArray(i + 6, 21) = Convert2dB(OUT_FLK)
            PhaseNoiseArray(i + 6, 22) = Convert2dB(OUT_FLR)
            PhaseNoiseArray(i + 6, 23) = Convert2dB(OUT_DivMult_FLR)
            PhaseNoiseArray(i + 6, 24) = -1000
            PhaseNoiseArray(i + 6, 25) = -1000
            PhaseNoiseArray(i + 6, 26) = -1000

            If frm.chkbox_PN_ComparisonTrace.Checked And (i > -1) Then
                PhaseNoiseArray(i + 6, 27) = NoiseComparisonTrace.Value(i)
            Else
                PhaseNoiseArray(i + 6, 27) = -1000
            End If

        Next i



        NoiseMetrics.Area = 2 * Area


        If frm.chkbox_PN_Autoscale.Checked Then
            Ymin = 10 * Math.Floor((Ymin - 6) / 10)
            Ymax = 10 * Math.Ceiling((Ymax + 6) / 10)

            If Ymin < -200 Then Ymin = -200
            frm.txtbox_PN_Ymin.Text = Ymin
            frm.txtbox_PN_Ymax.Text = Ymax


        Else
            Ymin = CInt(frm.txtbox_PN_Ymin.Text)
            Ymax = CInt(frm.txtbox_PN_Ymax.Text)
        End If

        frm.chart_PN_Primary.ChartAreas(0).AxisY.Minimum = Ymin
        frm.chart_PN_Primary.ChartAreas(0).AxisY.Maximum = Ymax
        frm.chart_PN_Decomposition.ChartAreas(0).AxisY.Minimum = Ymin
        frm.chart_PN_Decomposition.ChartAreas(0).AxisY.Maximum = Ymax

        frm.txtbox_PN_NoiseFloor.Text = Convert2dB(NoiseMetrics.Area / (2 * (NoiseMetrics.IntLimitHigh - NoiseMetrics.IntLimitLow))).ToString("####.#")
        frm.txtbox_PN_TotalNoiseArea.Text = (NoiseMetrics.Area).ToString("0.###e0")
        frm.txtbox_PN_RMSJitter.Text = 1.0E+15 * (Math.Sqrt(NoiseMetrics.Area) * NoiseMetrics.Divide / (2 * Math.PI * NoiseMetrics.Fvco)).ToString("0.###e0")

        frm.txtbox_PN_RMSPhaseError.Text = (180 / Math.PI * Math.Sqrt(NoiseMetrics.Area)).ToString("0.###")
        frm.txtbox_PN_EVM.Text = (100 * (Convert.ToDouble(frm.txtbox_PN_RMSPhaseError.Text) * Math.PI) / 180).ToString("##.###")
        frm.txtbox_PN_SNR.Text = Convert2dB(NoiseMetrics.Area).ToString("####.#")
    End Sub

    Function CalculateOutputFloor(ByVal Fout As Double, ByVal Frequencies As String(), ByVal Floors As String())
        Dim i As Integer
        If (Fout < Frequencies(0) + 0.0000000001) Or (Frequencies.Count = 0) Then
            CalculateOutputFloor = Floors(0)
        ElseIf (Fout > Frequencies(Frequencies.Count - 1) - 0.0000000001) Then
            CalculateOutputFloor = Floors(Frequencies.Count - 1)
        Else
            CalculateOutputFloor = Floors(Frequencies.Count - 1)
            For i = 0 To Frequencies.Count - 2
                If (Fout > Frequencies(i) - 0.0000000001) And (Fout < Frequencies(i + 1) + 0.0000000001) Then
                    If (Floors(i + 1) > -500) And (Floors(i) > -500) Then
                        CalculateOutputFloor = Floors(i) + (Fout - Frequencies(i)) * (Floors(i + 1) - Floors(i)) / (Frequencies(i + 1) - Frequencies(i))
                        Exit For
                    Else
                        CalculateOutputFloor = Floors(i)
                        Exit For
                    End If


                End If
            Next i
        End If

    End Function

    Function ResolveNoiseParameters(ByRef NO1 As Double, ByRef NO2 As Double, ByRef NO3 As Double, ByRef NS1 As Double, ByRef NS2 As Double, ByRef NS3 As Double, ByRef Frequency As Double, ByRef NS_PNF3 As Double, ByRef NS_PNF2 As Double, ByRef NS_PNF As Double) As Boolean
        '   This routine takes strings of offsets and noises and the frequency and resolves this into the VCO Noise parameters normalized to 1 GHz carrier and 1 MHz Offset

        Dim x As Double, y As Double, A1 As Double, A2 As Double, A3 As Double, NumOffsets As Integer, i As Integer, OffsetOrder1 As Integer, OffsetOrder2 As Integer, OffsetOrder3 As Integer
        Dim MinOffset As Double

        MinOffset = 0.000000000001
        '   Offset isn't used.  Then this is used to make the real NS1,2,3 negative so GUI can be flagged to tell user.

        OffsetOrder1 = 1
        OffsetOrder2 = 2
        OffsetOrder3 = 3

        '   Zero out any repeat offsets
        If Math.Abs(NO1 - NO2) < MinOffset Then NO1 = 0
        If Math.Abs(NO1 - NO3) < MinOffset Then NO1 = 0
        If Math.Abs(NO2 - NO3) < MinOffset Then NO2 = 0

        '   Zero out any zero offsets
        If (NO1 < MinOffset) Then
            NO1 = 0
            NS1 = 0
        End If

        If (NO2 < MinOffset) Then
            NO2 = 0
            NS2 = 0
        End If

        If (NO3 < MinOffset) Then
            NO3 = 0
            NS3 = 0
        End If

        '   Order the Offsets from lowest to highest
        If NO1 > NO2 Then
            x = NO2
            NO2 = NO1
            NO1 = x

            x = NS2
            NS2 = NS1
            NS1 = x

            i = OffsetOrder2
            OffsetOrder2 = OffsetOrder1
            OffsetOrder1 = i

        End If
        If NO2 > NO3 Then
            x = NO3
            NO3 = NO2
            NO2 = x

            x = NS3
            NS3 = NS2
            NS2 = x

            i = OffsetOrder3
            OffsetOrder3 = OffsetOrder2
            OffsetOrder2 = i

        End If
        If NO1 > NO2 Then
            x = NO2
            NO2 = NO1
            NO1 = x

            x = NS2
            NS2 = NS1
            NS1 = x

            i = OffsetOrder2
            OffsetOrder2 = OffsetOrder1
            OffsetOrder1 = i

        End If

        '   Ensure that offsets have decreasing noise
        If (NS3 > NS2) Then
            NS3 = 0
            NO3 = 0
        End If

        If (NS2 > NS1) Then
            NS2 = 0
            NO2 = 0
        End If

        '   Shift all 0 offsets to the end
        If NO1 < MinOffset Then
            NO1 = NO2
            NS1 = NS2
            NO2 = NO3
            NS2 = NS3
            NO3 = 0
            NS3 = 0

            i = OffsetOrder1
            OffsetOrder1 = OffsetOrder2
            OffsetOrder2 = OffsetOrder3
            OffsetOrder3 = i

            If NO1 < MinOffset Then
                NO1 = NO2
                NS1 = NS2
                NO2 = 0
                NS2 = 0
                NO3 = 0
                NS3 = 0

                i = OffsetOrder1
                OffsetOrder1 = OffsetOrder2
                OffsetOrder2 = OffsetOrder3
                OffsetOrder3 = i
            End If

        End If

        If NO2 < MinOffset Then
            NO2 = NO3
            NS2 = NS3
            NO3 = 0
            NS3 = 0

            i = OffsetOrder2
            OffsetOrder2 = OffsetOrder3
            OffsetOrder3 = i
        End If
        '   Delete any zero offsets and count no-zero offsets
        NumOffsets = 0

        If NO1 > 0.000000000001 Then
            NumOffsets = NumOffsets + 1
            NS1 = 10 ^ (NS1 / 10)
        Else
            NS1 = 0
        End If

        If NO2 > 0.000000000001 Then
            NumOffsets = NumOffsets + 1
            NS2 = 10 ^ (NS2 / 10)
        Else
            NS2 = 0
        End If
        If NO3 > 0.000000000001 Then
            NumOffsets = NumOffsets + 1
            NS3 = 10 ^ (NS3 / 10)
        Else
            NS3 = 0
        End If

        If NumOffsets = 0 Or NumOffsets > 3 Then
            NS_PNF3 = -1000
            NS_PNF2 = -1000
            NS_PNF = -1000
            ResolveNoiseParameters = False
            Exit Function
        End If

        If NumOffsets = 3 Then
            x = 10 * Math.Log(NS1 / NS2) / Math.Log(NO2 / NO1)
            y = 10 * Math.Log(NS2 / NS3) / Math.Log(NO3 / NO2)
            If (x > 29.5) Or (y > 20.5) Then
                '   Either 1/f^3 component is invalid or first point is unnecessary.  Either case, regard first point
                NumOffsets = 2

                NO1 = NO2
                NS1 = NS2

                NO2 = NO3
                NS2 = NS3

            ElseIf (x < 20.5) Or (y > 19.5) Or (y < 0.5) Then
                '   20.5 < x < 29.5  and 0.5 < y < 19.5 is required for 3 point model. If it's not valid, then go to 2 point model

                NumOffsets = 2

            Else   ' // 1/f^3 , 1/f^2, and PNF
                ' Old way
                x = NO1 / NO2
                y = NO2 / NO3

                A1 = -x * y * y + y * y * x * x * x + y - x * y + 1.0# - x
                A2 = y * y * x * x - x * x * y + x * y - x + 1.0# - y * y
                A3 = -x * x * y * y + x * x * y * y * y - x * y * y + x * y * y * y + 1.0# - y * y

                NS_PNF3 = NS1 * (y + 1.0#) / A1 - NS2 * (1.0# + x * y) / (x * x * A2) + NS3 * (x + 1.0#) / (x * x * A3)
                NS_PNF2 = -NS1 * x * x * x * (y * y + y + 1.0#) / A1 + NS2 * (1.0# + x * y + x * x * y * y) / A2 - NS3 * (1.0# + x + x * x) / A3
                NS_PNF = NS1 * y * y * x * x * x / A1 - NS2 * y * y / A2 + NS3 / A3

                NS_PNF3 = NS_PNF3 * NO1 ^ 3
                NS_PNF2 = NS_PNF2 * NO2 ^ 2

                ' Simplified Way New
                'NS_PNF2 = (NS2 * NO2 ^ 3 - NS3 * NO2 ^ 3 - NS1 * NO1 ^ 3) / (NO2 - NO1 - NO2 ^ 3 / NO3 ^ 2)
                'NS_PNF = NS3 - NS_PNF2 / NO3 ^ 2
                'NS_PNF3 = (NS1 - NS_PNF2 / NO1 ^ 2) * NO1 ^ 3

            End If
        End If

        If NumOffsets = 2 Then
            ' Calculate Slope Per Decade
            x = 10 * Math.Log(NS1 / NS2) / Math.Log(NO2 / NO1)

            If x < 1 Then    ' Phase Noise Floor
                NS_PNF3 = 0
                NS_PNF2 = 0
                NS_PNF = NS1
            ElseIf x < 19.5 Then  '  1/f^2 and PNF
                NS_PNF3 = 0
                NS_PNF = (NS1 * NO1 ^ 2 - NS2 * NO2 ^ 2) / (NO1 ^ 2 - NO2 ^ 2)
                NS_PNF2 = NO1 ^ 2 * (NS1 - NS_PNF)
            ElseIf (x < 20.5) Then ' Both offsets on 1/f^2
                NS_PNF3 = 0
                NS_PNF2 = NS1 * NO1 ^ 2
                NS_PNF = 0
            ElseIf (x < 29.5) Then   ' 1/f^3 + 1/f^2
                NS_PNF = 0
                NS_PNF2 = (NS1 * NO1 ^ 3 - NS2 * NO2 ^ 3) / (NO1 - NO2)
                NS_PNF3 = NS1 * NO1 ^ 3 - NS_PNF2 * NO1
            Else  '        Both on 1/f^3
                NS_PNF3 = NS1 * (NO1 ^ 3)
                NS_PNF2 = 0
                NS_PNF = 0
            End If
        End If

        If NumOffsets = 1 Then
            NS_PNF3 = 0
            NS_PNF2 = NS1 * NO1 ^ 2
            NS_PNF = 0
        End If

        '   Scale Back Units
        If (NS_PNF3 > 1.0E-100) Then
            NS_PNF3 = Convert2dB(NS_PNF3) - 20 * Math.Log(Frequency / 1000) / Math.Log(10.0#)
        Else
            NS_PNF3 = -1000
            OffsetOrder3 = -OffsetOrder3
        End If
        If (NS_PNF2 > 1.0E-100) Then
            NS_PNF2 = Convert2dB(NS_PNF2) - 20 * Math.Log(Frequency / 1000) / Math.Log(10.0#)
        Else
            NS_PNF2 = -1000
            OffsetOrder2 = -OffsetOrder2
        End If
        If (NS_PNF > 1.0E-100) Then
            NS_PNF = Convert2dB(NS_PNF) - 10 * Math.Log(Frequency / 1000) / Math.Log(10.0#)
        Else
            NS_PNF = -1000
            OffsetOrder1 = -OffsetOrder1
        End If

        '   Now negate any offsets that are not valid
        If (OffsetOrder1 = -1) Or (OffsetOrder2 = -1) Or (OffsetOrder3 = -1) Then
            NO1 = -1
        ElseIf (OffsetOrder1 = -2) Or (OffsetOrder2 = -2) Or (OffsetOrder3 = -2) Then
            NO2 = -1
        ElseIf (OffsetOrder1 = -3) Or (OffsetOrder2 = -3) Or (OffsetOrder3 = -3) Then
            NO3 = -1
        End If
        ResolveNoiseParameters = True

    End Function

    Sub CalculateNoiseCrossoverMetrics(ByRef NoiseMetrics As PhaseNoiseMetrics, ByRef CX_InBand As Double, ByRef CX_PLL As Double, ByRef CX_VCO_F32 As Double, ByRef CX_VCO_F20 As Double)
        Dim x As Double, y As Double, z As Double, PLL As Double, VCO As Double, Low As Double, High As Double
        Dim i As Integer, N As Double

        '   Normalize Everything to 1 GHz
        N = 1000000000.0# / NoiseMetrics.Fpd

        '   Calculate PLL to VCO Noise Crossover
        Low = 0.00000001
        High = 1000000000000.0#
        y = NoiseMetrics.PLL_FOM + 20 * Math.Log(N) / Math.Log(10.0#) + 10 * Math.Log(NoiseMetrics.Fpd) / Math.Log(10.0#)

        y = 10 ^ (y / 10)
        z = 10 ^ (NoiseMetrics.VCO_FLR / 10)

        '   Sweep Through.  x is in MHz
        For i = 1 To 100
            x = (Low + High) / 2
            PLL = y + 10 ^ (NoiseMetrics.PLL_Flicker / 10) / x / 100
            VCO = z + 10 ^ (NoiseMetrics.VCO_F3 / 10) / x ^ 3 + 10 ^ (NoiseMetrics.VCO_F2 / 10) / x ^ 2

            If PLL > VCO Then
                High = x
            Else
                Low = x
            End If
        Next i

        CX_InBand = (Low + High) / 2 * 1000000.0#

        '   Calculate the PLL 1/f to FOM Crossover
        x = NoiseMetrics.PLL_Flicker - NoiseMetrics.PLL_FOM + Convert2dB(NoiseMetrics.Fpd) - 140
        CX_PLL = 10 ^ (x / 10)

        '   Calculate VCO Noise Crossover Points
        CX_VCO_F32 = 10 ^ ((NoiseMetrics.VCO_F3 - NoiseMetrics.VCO_F2) / 10) * 1000000.0#
        CX_VCO_F20 = 10 ^ ((NoiseMetrics.VCO_F2 - NoiseMetrics.VCO_FLR) / 20) * 1000000.0#

    End Sub

    Sub RawPhaseNumberCalculations(frm As TIPLLatinumForm)
        Dim NS_OSC_PNF3 As Double, NS_OSC_PNF2 As Double, NS_OSC_PNF As Double

        Dim VCO_NO1 As Double, VCO_NO2 As Double, VCO_NO3 As Double, OSC_NO1 As Double, OSC_NO2 As Double, OSC_NO3 As Double
        Dim VCO_NS1 As Double, VCO_NS2 As Double, VCO_NS3, OSC_NS1 As Double, OSC_NS2 As Double, OSC_NS3 As Double
        Dim MinFrequency As Double, MaxFrequency As Double, Frequency As Double
        Dim tempMinF3, tempMinF2, tempMinFLR, tempMaxF3, tempMaxF2, tempMaxFLR As Double
        Dim VCO_F3 As Double, VCO_F2 As Double, VCO_F As Double, Fvco As Double

        OSC_NO1 = Convert.ToDouble(frm.txtbox_PN_OSC_Offset1.Text) / 1000
        OSC_NO2 = Convert.ToDouble(frm.txtbox_PN_OSC_Offset2.Text) / 1000
        OSC_NO3 = Convert.ToDouble(frm.txtbox_PN_OSC_Offset3.Text) / 1000

        OSC_NS1 = Convert.ToDouble(frm.txtbox_PN_OSC_Noise1.Text)
        OSC_NS2 = Convert.ToDouble(frm.txtbox_PN_OSC_Noise2.Text)
        OSC_NS3 = Convert.ToDouble(frm.txtbox_PN_OSC_Noise3.Text)

        Frequency = Convert.ToDouble(frm.txtbox_PN_OSC_Metrics_Fosc.Text)
        Call ResolveNoiseParameters(OSC_NO1, OSC_NO2, OSC_NO3, OSC_NS1, OSC_NS2, OSC_NS3, Frequency, NS_OSC_PNF3, NS_OSC_PNF2, NS_OSC_PNF)

        frm.txtbox_PN_OSC_F3.Text = NS_OSC_PNF3.ToString("####.#")
        frm.txtbox_PN_OSC_F2.Text = NS_OSC_PNF2.ToString("####.#")
        frm.txtbox_PN_OSC_FLR.Text = NS_OSC_PNF.ToString("####.#")

        Fvco = Convert.ToDouble(frm.txtbox_Diagram_Fvco.Text)

        MinFrequency = Convert.ToDouble(frm.txtbox_PN_VCO_Ftest1.Text)

        VCO_NO1 = Convert.ToDouble(frm.txtbox_PN_VCO_Offset1_Ftest1.Text) / 1000
        VCO_NO2 = Convert.ToDouble(frm.txtbox_PN_VCO_Offset2_Ftest1.Text) / 1000
        VCO_NO3 = Convert.ToDouble(frm.txtbox_PN_VCO_Offset3_Ftest1.Text) / 1000

        VCO_NS1 = Convert.ToDouble(frm.txtbox_PN_VCO_Noise1_Ftest1.Text)
        VCO_NS2 = Convert.ToDouble(frm.txtbox_PN_VCO_Noise2_Ftest1.Text)
        VCO_NS3 = Convert.ToDouble(frm.txtbox_PN_VCO_Noise3_Ftest1.Text)
        Call ResolveNoiseParameters(VCO_NO1, VCO_NO2, VCO_NO3, VCO_NS1, VCO_NS2, VCO_NS3, MinFrequency, tempMinF3, tempMinF2, tempMinFLR)

        MaxFrequency = Convert.ToDouble(frm.txtbox_PN_VCO_Ftest2.Text)

        VCO_NO1 = Convert.ToDouble(frm.txtbox_PN_VCO_Offset1_Ftest2.Text) / 1000
        VCO_NO2 = Convert.ToDouble(frm.txtbox_PN_VCO_Offset2_Ftest2.Text) / 1000
        VCO_NO3 = Convert.ToDouble(frm.txtbox_PN_VCO_Offset3_Ftest2.Text) / 1000

        VCO_NS1 = Convert.ToDouble(frm.txtbox_PN_VCO_Noise1_Ftest2.Text)
        VCO_NS2 = Convert.ToDouble(frm.txtbox_PN_VCO_Noise2_Ftest2.Text)
        VCO_NS3 = Convert.ToDouble(frm.txtbox_PN_VCO_Noise3_Ftest2.Text)

        Call ResolveNoiseParameters(VCO_NO1, VCO_NO2, VCO_NO3, VCO_NS1, VCO_NS2, VCO_NS3, MaxFrequency, tempMaxF3, tempMaxF2, tempMaxFLR)
        '   Calculate the noise metrics for Fvco
        If Math.Abs(MaxFrequency - MinFrequency) < 0.1 Then
            VCO_F3 = tempMinF3
            VCO_F2 = tempMinF2
            VCO_F = tempMinFLR
        ElseIf Fvco > MaxFrequency Then
            VCO_F3 = tempMaxF3
            VCO_F2 = tempMaxF2
            VCO_F = tempMaxFLR
        ElseIf Fvco < MinFrequency Then
            VCO_F3 = tempMinF3
            VCO_F2 = tempMinF2
            VCO_F = tempMinFLR
        Else
            VCO_F3 = tempMinF3 + (MaxFrequency - Fvco) * (tempMaxF3 - tempMinF3) / (MaxFrequency - MinFrequency)
            VCO_F2 = tempMinF2 + (MaxFrequency - Fvco) * (tempMaxF2 - tempMinF2) / (MaxFrequency - MinFrequency)
            VCO_F = tempMinFLR + (MaxFrequency - Fvco) * (tempMaxFLR - tempMinFLR) / (MaxFrequency - MinFrequency)
        End If

        frm.txtbox_PN_VCO_F3.Text = VCO_F3.ToString("####.###")
        frm.txtbox_PN_VCO_F2.Text = VCO_F2.ToString("####.###")
        frm.txtbox_PN_VCO_FLR.Text = VCO_F.ToString("####.###")

    End Sub
    Function ExtrapolatePhaseNoise(Offset As Double, LowOffset As Double, HighOffset As Double, LowValue As Double, HighValue As Double)
        Dim EPSILON As Double

        '   This function extrapolates the value for the phase noise between LowOffset and HighOffset based on a Logarithmic interpolation

        EPSILON = 0.0000000001

        If ((LowOffset > -EPSILON) And (LowOffset < EPSILON)) Or (HighOffset < EPSILON) Or (Math.Abs(HighOffset - LowOffset) < EPSILON) Or (Offset < LowOffset + EPSILON) Then
            ExtrapolatePhaseNoise = LowValue
        ElseIf Offset > HighOffset - EPSILON Then
            ExtrapolatePhaseNoise = HighValue
        Else
            ExtrapolatePhaseNoise = LowValue + (HighValue - LowValue) * Math.Log10(Offset / LowOffset) / Math.Log10(HighOffset / LowOffset)
        End If
    End Function
    Function RescaleImportedNoiseData(NoiseMetrics As PhaseNoiseMetrics, ImportedData As ImportedNoiseData) As ImportedNoiseData
        Dim i As Long, GraphRatio As Double, GraphOffset As Double, LowOffset As Double, LowValue As Double, HighOffset As Double, HighValue As Double
        Dim ReadOffset As Double, ReadValue As Double, j As Long, ReadRatio As Double


        ReDim RescaleImportedNoiseData.Value(5001)


        '   Calculate Offsets
        GraphRatio = (NoiseMetrics.Fmax / NoiseMetrics.Fmin) ^ (1 / (NoiseMetrics.NumPoints - 1))
        ReadRatio = (ImportedData.Fmax / ImportedData.Fmin) ^ (1 / (ImportedData.NumPoints - 1))

        RescaleImportedNoiseData.Fmin = NoiseMetrics.Fmin
        RescaleImportedNoiseData.Fmax = NoiseMetrics.Fmax
        RescaleImportedNoiseData.NumPoints = NoiseMetrics.NumPoints


        '   Now go through other points in graph and find correspoinding imported data value
        GraphOffset = NoiseMetrics.Fmin
        ReadOffset = ImportedData.Fmin

        LowOffset = -1
        LowValue = 0
        HighOffset = -1
        HighValue = 0


        j = 0
        For i = 0 To NoiseMetrics.NumPoints - 1


            While (HighOffset < GraphOffset) And (j < ImportedData.NumPoints)

                ReadValue = ImportedData.Value(j)

                If (HighOffset < GraphOffset + 0.000001) Then
                    LowOffset = HighOffset
                    LowValue = HighValue
                End If

                If (ReadOffset < GraphOffset - 0.00000001) Then
                    LowOffset = ReadOffset
                    LowValue = ReadValue
                End If

                If ReadOffset > GraphOffset - 0.00000001 Then
                    HighOffset = ReadOffset
                    HighValue = ReadValue
                End If
                ReadOffset = ReadOffset * ReadRatio

                j = j + 1

            End While

            If (LowOffset < 0) Then
                LowOffset = HighOffset
                LowValue = HighValue
            End If
            '   Extrapolate Value based on Low and high value
            RescaleImportedNoiseData.Value(i) = ExtrapolatePhaseNoise(GraphOffset, LowOffset, HighOffset, LowValue, HighValue)
            GraphOffset = GraphOffset * GraphRatio
        Next i


    End Function

    Function CreateImportedNoiseData(FilePath As String, NoiseMetrics As PhaseNoiseMetrics) As ImportedNoiseData
        Dim i As Long, Ratio As Double, GraphOffset As Double, LowOffset As Double, LowValue As Double, HighOffset As Double, HighValue As Double
        Dim Buffer As String, Buffer2 As String, ReadOffset As Double, ReadValue As Double


        ReDim CreateImportedNoiseData.Value(5001)
        Buffer = ""
        Buffer2 = ""

        '   Calculate Offsets
        Ratio = (NoiseMetrics.Fmax / NoiseMetrics.Fmin) ^ (1 / (NoiseMetrics.NumPoints - 1))

        CreateImportedNoiseData.Fmin = NoiseMetrics.Fmin
        CreateImportedNoiseData.Fmax = NoiseMetrics.Fmax
        CreateImportedNoiseData.NumPoints = NoiseMetrics.NumPoints

        FileOpen(1, FilePath, OpenMode.Input)

        '   Now go through other points in graph and find correspoinding imported data value
        GraphOffset = NoiseMetrics.Fmin / Ratio
        LowOffset = -1
        LowValue = 0
        HighOffset = -1
        HighValue = 0

        For i = 0 To NoiseMetrics.NumPoints - 1
            '   Start with the Desired Graph Offset
            GraphOffset = GraphOffset * Ratio

            '   If LowReadOffset=-1 or HighReadOffset<GraphOffset then Read On
            While (HighOffset < GraphOffset) And Not (EOF(1))
                Buffer = "#"
                While InStr(Buffer, "#") > 0
                    Buffer = LineInput(1)
                End While

                '   Buffer is Assumed to be of format <offset> <delimiter> <noise>   But if there is no delimiter due to file misread error, then read in another and add
                If InStr(Buffer, " ") < 1 And InStr(Buffer, ",") < 1 And InStr(Buffer, Chr(9)) < 1 Then
                    Input(1, Buffer2)
                    Buffer = Buffer + "," + Buffer2
                End If

                If Buffer <> "" Then
                    '   Search for Delimiter.  First try tab,then comma, then space
                    If InStr(Buffer, Chr(9)) > 0 Then
                        ReadOffset = ParseAsDouble(Left(Buffer, InStr(Buffer, Chr(9)) - 1))
                        ReadValue = ParseAsDouble(Right(Buffer, Len(Buffer) - InStr(Buffer, Chr(9))))
                    ElseIf InStr(Buffer, " ") > 0 Then
                        ReadOffset = ParseAsDouble(Left(Buffer, InStr(Buffer, " ") - 1))
                        ReadValue = ParseAsDouble(Right(Buffer, Len(Buffer) - InStr(Buffer, " ")))
                    ElseIf InStr(Buffer, ",") > 0 Then
                        ReadOffset = ParseAsDouble(Left(Buffer, InStr(Buffer, ",") - 1))
                        ReadValue = ParseAsDouble(Right(Buffer, Len(Buffer) - InStr(Buffer, ",")))
                    End If

                    If (HighOffset < GraphOffset + 0.000001) Then
                        LowOffset = HighOffset
                        LowValue = HighValue
                    End If

                    If (ReadOffset < GraphOffset - 0.00000001) Then
                        LowOffset = ReadOffset
                        LowValue = ReadValue
                    End If

                    If ReadOffset > GraphOffset - 0.00000001 Then
                        HighOffset = ReadOffset
                        HighValue = ReadValue
                    End If

                End If

            End While

            '   Extrapolate Value based on Low and high value
            CreateImportedNoiseData.Value(i) = ExtrapolatePhaseNoise(GraphOffset, LowOffset, HighOffset, LowValue, HighValue)

        Next i

        FileClose(1)
    End Function

    Function CreateUsePointsData(FtestData As Double, Offset0 As Double, Offset1 As Double, Offset2 As Double, Offset3 As Double, Offset4 As Double, Offset5 As Double, Noise0 As Double, Noise1 As Double, Noise2 As Double, Noise3 As Double, Noise4 As Double, Noise5 As Double, NoiseMetrics As PhaseNoiseMetrics) As ImportedNoiseData
        Dim i As Long, j As Integer, Ratio As Double, GraphOffset As Double
        Dim x As Double, y As Double, Offset(5) As Double, Noise(5) As Double, Slope(5) As Integer, NumPoints As Integer, Epsilon As Double


        ReDim CreateUsePointsData.Value(5001)

        '   Calculate Offsets
        Ratio = (NoiseMetrics.Fmax / NoiseMetrics.Fmin) ^ (1 / (NoiseMetrics.NumPoints - 1))
        CreateUsePointsData.Frequency = FtestData * 1000000.0
        CreateUsePointsData.Fmin = NoiseMetrics.Fmin
        CreateUsePointsData.Fmax = NoiseMetrics.Fmax
        CreateUsePointsData.NumPoints = NoiseMetrics.NumPoints
        Epsilon = 0.000000000001


        Offset(0) = Offset0 * 1000
        Offset(1) = Offset1 * 1000
        Offset(2) = Offset2 * 1000
        Offset(3) = Offset3 * 1000
        Offset(4) = Offset4 * 1000
        Offset(5) = Offset5 * 1000

        Noise(0) = Noise0
        Noise(1) = Noise1
        Noise(2) = Noise2
        Noise(3) = Noise3
        Noise(4) = Noise4
        Noise(5) = Noise5


        '   Remove the 0 offset points
        NumPoints = 5
        For i = 0 To 5
            If Offset(i) < 0.000000000001 Then
                Offset(i) = Offset(NumPoints)
                Noise(i) = Noise(NumPoints)
                NumPoints = NumPoints - 1
            End If
        Next

        If NumPoints < 0 Then Exit Function

        '   Order the Points
        For i = 0 To NumPoints
            For j = NumPoints To i + 1 Step -1
                If Offset(i) > Offset(j) Then
                    x = Offset(i)
                    y = Offset(j)
                    Offset(i) = Offset(j)
                    Noise(i) = Noise(j)
                    Offset(j) = x
                    Noise(j) = y
                End If
            Next j
        Next i

        '   Create the Slopes
        Slope(0) = 0
        For i = 1 To NumPoints
            If Offset(i) > Offset(i - 1) + Epsilon Then
                Slope(i) = (Noise(i) - Noise(i - 1)) * Math.Log10(Offset(i) / Offset(i - 1))
            Else
                Slope(i) = 1
            End If
        Next i

        '   Create the Data
        GraphOffset = NoiseMetrics.Fmin / Ratio
        For i = 0 To NoiseMetrics.NumPoints - 1
            GraphOffset = GraphOffset * Ratio
            If GraphOffset < Offset(0) + Epsilon Then
                CreateUsePointsData.Value(i) = Noise(0)
            ElseIf GraphOffset > Offset(NumPoints) - Epsilon Then
                CreateUsePointsData.Value(i) = Noise(NumPoints)
            Else
                For j = NumPoints To 1 Step -1
                    If GraphOffset > Offset(j - 1) + Epsilon Then
                        CreateUsePointsData.Value(i) = Noise(j - 1) + Math.Log10(GraphOffset / Offset(j - 1)) * Slope(j)
                        Exit For
                    End If
                Next j
            End If
        Next i

    End Function


    Function CreateImportedLockTimeTrace(FilePath As String, GraphTimeMin As Double, GraphTimeMax As Double, Points As Long) As ImportedNoiseData
        Dim i As Long, TimeStep As Double, GraphTime As Double, ReadTime As Double, Value As Double
        Dim Row As Long, Buffer As String, DelimiterPosition As Integer
        Dim LastReadTime As Double, LastReadValue As Double

        ReDim CreateImportedLockTimeTrace.Value(5001)



        FileOpen(1, FilePath, OpenMode.Input)

        '   Now go through other points in graph and find correspoinding imported data value
        TimeStep = (GraphTimeMax - GraphTimeMin) / (Points - 1)
        GraphTime = GraphTimeMin
        ReadTime = -1
        LastReadTime = -1
        LastReadValue = 0
        Value = 0
        Buffer = ""

        For i = 0 To Points - 1
            GraphTime = GraphTimeMin + i * TimeStep

            '   Scan Data File for First item that exceeds
            For Row = 1 To 10000
                If (ReadTime > GraphTime - 0.00000001) Or EOF(1) Then
                    If (LastReadTime < 0) Or (ReadTime - LastReadTime < 0.0000000000001) Then
                        '   Use Last Point
                        CreateImportedLockTimeTrace.Value(i) = Value
                    Else
                        '   Use Raw Linear Approximation
                        CreateImportedLockTimeTrace.Value(i) = LastReadValue + (Value - LastReadValue) / (ReadTime - LastReadTime) * (GraphTime - LastReadTime)
                    End If
                    If EOF(1) And (CreateImportedLockTimeTrace.Value(i) > LastReadValue) Then
                        CreateImportedLockTimeTrace.Value(i) = LastReadValue
                    End If
                    Exit For
                Else
                    Input(1, Buffer)
                    If Buffer <> "" Then
                        '   Search for Delimiter.  First try tab,then comma, then space
                        DelimiterPosition = InStr(Buffer, Chr(9))
                        If DelimiterPosition < 1 Then
                            DelimiterPosition = InStr(Buffer, ",")
                        End If
                        If DelimiterPosition < 1 Then
                            DelimiterPosition = InStr(Buffer, " ")
                        End If

                        LastReadTime = ReadTime
                        LastReadValue = Value

                        ReadTime = ParseAsDouble(Left(Buffer, InStr(Buffer, Chr(9)) - 1)) * 1000000.0
                        Value = ParseAsDouble(Right(Buffer, Len(Buffer) - InStr(Buffer, Chr(9)))) * 0.000001

                    End If
                End If
            Next Row
        Next i
        FileClose(1)
    End Function

End Module