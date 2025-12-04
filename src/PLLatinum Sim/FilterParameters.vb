' PLLatinum Sim - PLL Simulation and Design Tool
' Copyright © 2025 Texas Instruments Incorporated - https://www.ti.com/
' SPDX-License-Identifier: MPL-2.0
' 
' This Source Code Form is subject to the terms of the Mozilla Public
' License, v. 2.0. If a copy of the MPL was not distributed with this
' file, You can obtain one at https://mozilla.org/MPL/2.0/.

Public Module FilterParameters
    Public Structure LoopFilter

        Public C1 As Double
        Public C2 As Double
        Public C3 As Double
        Public C4 As Double
        Public R1 As Double
        Public R2 As Double
        Public R3 As Double
        Public R4 As Double
        Public VCOCap As Double

        '   0 = Not Restricted (but still rounds to standard values), 1 = Rounded to listed value in restrict components combo box, 2 = Force value in restrict components combo box
        Public C1_Restrict As Integer
        Public C2_Restrict As Integer
        Public C3_Restrict As Integer
        Public C4_Restrict As Integer
        Public R1_Restrict As Integer
        Public R2_Restrict As Integer
        Public R3_Restrict As Integer
        Public R4_Restrict As Integer

        Public Kpd As Double
        Public Kvco As Double
        Public N As Double
        Public Phi As Double
        Public BW As Double
        Public Fpd As Double
        Public Gamma As Double
        Public T31 As Double
        Public T43 As Double
        Public MinHighOrderCap As Double

        Public D As Double
        Public VCOMult As Double

        Public Order As Integer
        Public Type As String
        Public AmpGain As Double

        Public DesignStrategy As String
        Public OptimalRMSBandwidth As Double
        Public MaxAchievableBandwidth As Double

        Public ResTol As Integer
        Public CapTol As Integer

        Public T1 As Double
        Public T2 As Double
        Public T3 As Double
        Public T4 As Double

        Public p0 As ComplexNumber
        Public p1 As ComplexNumber
        Public p2 As ComplexNumber
        Public p3 As ComplexNumber

        Public A0 As Double
        Public A1 As Double
        Public A2 As Double
        Public A3 As Double
        Public GainMargin As Double
        Public Stable As Boolean

    End Structure


    Function ParseString(InputString As String) As String
        If Len(InputString) < 2 Then
            ParseString = InputString
            Exit Function
        Else
            ParseString = ""
            For i = 1 To Len(InputString) - 1
                If Mid(InputString, i, 2) = "\n" Then
                    ParseString = ParseString + vbCrLf
                    i = i + 1
                Else
                    ParseString = ParseString + Mid(InputString, i, 1)
                End If
            Next i
            ParseString = ParseString + Right(InputString, 1)
        End If

    End Function
    Function ClosedLoopGain(Offset As Double, Filter As LoopFilter)
        Dim z As ComplexNumber, Z1 As ComplexNumber, Z2 As ComplexNumber, G As ComplexNumber, GH As ComplexNumber

        If Filter.Type = "Brick Wall" Then
            If Offset < Filter.BW Then
                ClosedLoopGain = Filter.N
                Exit Function
            Else
                ClosedLoopGain = 0
                Exit Function
            End If
        ElseIf Filter.Type = "Infinite Bandwidth" Or Offset < 0.000000001 Then
            ClosedLoopGain = Filter.N
            Exit Function
        ElseIf Filter.Type = "0 Hz Bandwidth" Then
            ClosedLoopGain = 0
            Exit Function
        End If

        Z1.real = 1
        Z1.imag = Filter.T2 * Offset

        Z2.real = Filter.A3 * Offset ^ 4 - Filter.A1 * Offset ^ 2
        Z2.imag = -Filter.A2 * Offset ^ 3 + Filter.A0 * Offset

        z = CDiv(Z1, Z2)

        G.real = Filter.Kpd * Filter.Kvco * Filter.AmpGain * z.imag / Offset
        G.imag = -Filter.Kpd * Filter.Kvco * Filter.AmpGain * z.real / Offset

        GH.real = G.real / Filter.N + 1
        GH.imag = G.imag / Filter.N
        ClosedLoopGain = CAbs(CDiv(G, GH))
    End Function

    Function VCOGain(Offset As Double, Filter As LoopFilter)
        Dim z As ComplexNumber, Z1 As ComplexNumber, Z2 As ComplexNumber, G As ComplexNumber, GH As ComplexNumber

        If Filter.Type = "Brick Wall" Then
            If Offset < Filter.BW Then
                VCOGain = 0
                Exit Function
            Else
                VCOGain = 1
                Exit Function
            End If
        ElseIf Filter.Type = "Infinite Bandwidth" Then
            VCOGain = 0
            Exit Function
        ElseIf Filter.Type = "0 Hz Bandwidth" Then
            VCOGain = 1
            Exit Function
        End If

        Z1.real = 1
        Z1.imag = Filter.T2 * Offset

        Z2.real = Filter.A3 * Offset ^ 4 - Filter.A1 * Offset ^ 2
        Z2.imag = -Filter.A2 * Offset ^ 3 + Filter.A0 * Offset

        z = CDiv(Z1, Z2)

        G.real = Filter.Kpd * Filter.Kvco * Filter.AmpGain * z.imag / Offset
        G.imag = -Filter.Kpd * Filter.Kvco * Filter.AmpGain * z.real / Offset

        GH.real = G.real / Filter.N + 1
        GH.imag = G.imag / Filter.N

        VCOGain = CAbs(CInv(GH))

    End Function

    Function OpenLoopGain(Offset As Double, Filter As LoopFilter)
        Dim z As ComplexNumber, Z1 As ComplexNumber, Z2 As ComplexNumber

        If (Filter.Type = "Infinite Bandwidth") Or (Filter.Type = "0 Hz Bandwidth") Or (Filter.Type = "Brick Wall") Then
            OpenLoopGain = 1
            Exit Function
        End If

        Z1.real = 1
        Z1.imag = Filter.T2 * Offset

        Z2.real = Filter.A3 * Offset ^ 4 - Filter.A1 * Offset ^ 2
        Z2.imag = -Filter.A2 * Offset ^ 3 + Filter.A0 * Offset

        z = CDiv(Z1, Z2)

        OpenLoopGain = Filter.Kpd * Filter.Kvco * Filter.AmpGain * CAbs(z) / Offset / Filter.N
    End Function

    Function OpenLoopPhase(Offset As Double, Filter As LoopFilter)
        Dim z As ComplexNumber, Z1 As ComplexNumber, Z2 As ComplexNumber

        If (Filter.Type = "Infinite Bandwidth") Or (Filter.Type = "0 Hz Bandwidth") Or (Filter.Type = "Brick Wall") Then
            OpenLoopPhase = 180
            Exit Function
        End If

        Z1.real = 1
        Z1.imag = Filter.T2 * Offset

        Z2.real = Filter.A3 * Offset ^ 4 - Filter.A1 * Offset ^ 2
        Z2.imag = -Filter.A2 * Offset ^ 3 + Filter.A0 * Offset

        z = CDiv(Z1, Z2)

        '   Remember that this is divided by s, this is why I swap arguements to convert to PM
        OpenLoopPhase = Math.Atan(-z.real / z.imag) * 180 / Math.PI
    End Function

    Public Sub CalculateFilterCharacteristics(ByRef Filter As LoopFilter)

        Dim BWmin As Double, BWmax As Double, BW As Double, i As Integer, x As Double, y As Double, z As Double, a As Double, b As Double
        Dim R1 As Double, R2 As Double, R3 As Double, R4 As Double, C1 As Double, C2 As Double, C3 As Double, C4 As Double
        Dim A0 As Double, A1 As Double, A2 As Double, A3 As Double, T1 As Double, T2 As Double, T3 As Double, T4 As Double


        If Filter.Type = "Brick Wall" Then
            Filter.Phi = 180
            Filter.BW = Filter.BW * 1000 * 2 * Math.PI
            Filter.T1 = -1
            Filter.T2 = -1
            Filter.T3 = -1
            Filter.T4 = -1
            Filter.GainMargin = 1000
            Filter.Stable = True
            Exit Sub
        ElseIf Filter.Type = "Infinite Bandwidth" Then
            Filter.Phi = 180
            Filter.BW = 1.0E+32
            Filter.T1 = -1
            Filter.T2 = -1
            Filter.T3 = -1
            Filter.T4 = -1
            Filter.GainMargin = 1000
            Filter.Stable = True
            Exit Sub
        ElseIf Filter.Type = "0 Hz Bandwidth" Then
            Filter.Phi = 180
            Filter.BW = 1
            Filter.T1 = -1
            Filter.T2 = -1
            Filter.T3 = -1
            Filter.T4 = -1
            Filter.GainMargin = 1000
            Filter.Stable = True
            Exit Sub
        End If

        If ("Ideal NonComponent" <> Filter.Type) Then
            '   Bail if filter has no zero or no poles
            If (Filter.R2 < 0.00001) Or (Filter.C2 < 0.000000000000001) Or ((Filter.C1 < 0.000000000000001) And (Filter.C3 < 0.000000000000001) And (Filter.C4 < 0.000000000000001)) Then
                Filter.GainMargin = -1000
                Filter.Stable = False
                Filter.Type = "Undefined"
                Exit Sub
            End If
        End If

        C1 = Filter.C1
        C2 = Filter.C2
        C3 = Filter.C3
        C4 = Filter.C4
        R1 = Filter.R1
        R2 = Filter.R2
        R3 = Filter.R3
        R4 = Filter.R4

        '   Combine Capacitors if degenerate filter
        If (Filter.R4 < 0.0000001) Then
            C3 = C3 + C4
            C4 = 0
        End If

        If (Filter.R3 < 0.0000001) Then
            C1 = C1 + C3
            C3 = 0
        End If

        '   Add in VCO Input Capacitance
        If (Filter.R4 > 0.000001) Then
            C4 = C4 + Filter.VCOCap
            Filter.MinHighOrderCap = Filter.C4
        ElseIf (Filter.R3 > 0.000001) Then
            C3 = C3 + Filter.VCOCap
            Filter.MinHighOrderCap = Filter.C3
        ElseIf (Filter.Type = "Passive") Then
            C1 = C1 + Filter.VCOCap
            Filter.MinHighOrderCap = Filter.C1
        End If





        '   Calculate T2 and Filter Coefficients
        If Filter.Type = "Passive" Then
            Filter.T2 = R2 * C2
            Filter.A3 = C1 * C2 * C3 * C4 * Filter.R2 * Filter.R3 * Filter.R4
            Filter.A2 = C1 * C2 * Filter.R2 * Filter.R3 * (C3 + C4) + Filter.R4 * C4 * (C2 * C3 * Filter.R3 + C1 * C3 * Filter.R3 + C1 * C2 * Filter.R2 + C2 * C3 * Filter.R2)
            Filter.A1 = Filter.R2 * C2 * (C1 + C3 + C4) + Filter.R3 * (C1 + C2) * (C3 + C4) + Filter.R4 * C4 * (C1 + C2 + C3)
            Filter.A0 = C1 + C2 + C3 + C4
        ElseIf Filter.Type = "Active Type A" Then
            Filter.T2 = R2 * C2
            Filter.A0 = C2
            Filter.A1 = Filter.A0 * (Filter.R1 * C1 + Filter.R3 * C3 + Filter.R4 * C4 + C4 * Filter.R3)
            Filter.A2 = Filter.A0 * (Filter.R1 * C1 * (Filter.R3 * C3 + Filter.R4 * C4 + C4 * Filter.R3) + Filter.R3 * C3 * Filter.R4 * C4)
            Filter.A3 = C1 * C2 * C3 * C4 * Filter.R1 * Filter.R3 * Filter.R4

        ElseIf Filter.Type = "Active Type B" Or Filter.Type = "Active Type C" Then
            Filter.T2 = R2 * C2
            Filter.A0 = C1 + C2
            Filter.A1 = C1 * C2 * Filter.R2 + (C1 + C2) * (Filter.R3 * C3 + Filter.R4 * C4 + Filter.R3 * C4)
            Filter.A2 = C3 * C4 * Filter.R3 * Filter.R4 * (C1 + C2) + C1 * C2 * Filter.R2 * (C3 * Filter.R3 + C4 * Filter.R4 + Filter.R3 * C4)
            Filter.A3 = C1 * C2 * C3 * C4 * Filter.R2 * Filter.R3 * Filter.R4
        ElseIf Filter.Type = "Ideal NonComponent" Then
            Filter.T2 = Filter.R1
            Filter.A0 = Filter.C1
            Filter.A1 = Filter.C2
            Filter.A2 = Filter.C3
            Filter.A3 = Filter.C4
        Else
            Exit Sub
        End If

        '   Demote the filter order
        If (4 = Filter.Order) And (Filter.A3 < 1.0E-50) Then
            Filter.Order = 3
        End If

        If (3 = Filter.Order) And (Filter.A2 < 1.0E-50) Then
            Filter.Order = 2
        End If

        '   Calculate Poles T1, T3, and T4

        If (Filter.Type = "Active Type A") Or (Filter.Type = "Active Type B") Or (Filter.Type = "Active Type C") Then
            If (Filter.Type = "Active Type A") Then
                T1 = R1 * C1
            Else
                T1 = R2 * C2 * C1 / (C1 + C2)
            End If

        ElseIf (Filter.Type = "Passive") Or (Filter.Type = "Ideal NonComponent") Then


        End If

        T2 = Filter.T2
        A0 = Filter.A0
        A1 = Filter.A1
        A2 = Filter.A2
        A3 = Filter.A3


        '   Calculate BW numerically
        BWmin = 0
        BWmax = 2 * Math.PI * Filter.Fpd
        BW = BWmax / 10

        For i = 1 To 500
            '   Move Boundaries closer to BW
            If OpenLoopGain(BW, Filter) > 1 Then
                BWmin = BW
            Else
                BWmax = BW
            End If

            BW = (BWmin + BWmax) / 2
        Next i

        Filter.BW = BW

        Filter.Gamma = BW * BW * T2 * A1 / A0
        Filter.Phi = OpenLoopPhase(BW, Filter)

        '   Filter Poles

        If (Filter.Type = "Active Type A") Or (Filter.Type = "Active Type B") Or (Filter.Type = "Active Type C") Then

            If (Filter.Type = "Active Type A") Then
                T1 = R1 * C1
            Else
                T1 = R2 * C2 / (C1 + C2)
            End If

            If (Filter.Order < 3) Then
                T3 = 0
                T4 = 0
            ElseIf (Filter.Order < 4) Then
                T3 = R3 * C3
                T4 = 0
            Else
                x = C3 * R3 + C4 * R3 + C4 * R4
                y = Math.Sqrt((C3 * R3 + C4 * R3 + C4 * R4) ^ 2 - 4 * C3 * C4 * R3 * R4)
                T3 = (x + y) / 2
                T4 = (x - y) / 2
            End If

        ElseIf (Filter.Type = "Passive") Or (Filter.Type = "Ideal NonComponent") Then

            If (Filter.Order < 3) Then
                T1 = A1 / A0
                T3 = 0
                T4 = 0
            ElseIf (Filter.Order < 4) Then
                x = A1 / A0
                y = A2 / A0
                T1 = (x + Math.Sqrt(x * x - 4 * y)) / 2
                T3 = (x - Math.Sqrt(x * x - 4 * y)) / 2
                T4 = 0
            Else
                a = 10000
                b = -10000
                x = 1

                For i = 0 To 500
                    z = x * x * x - 2 * (A1 / A0) * x * x + x * ((A1 / A0) ^ 2 + A2 / A0) + (A3 / A0 - A1 * A2 / (A0 * A0))

                    '   Adjust Bounds Accordingly
                    If (z > 0) Then
                        a = x
                    Else
                        b = x
                    End If
                    x = (a + b) / 2
                Next i

                y = x * x - A1 / A0 * x + A2 / A0
                z = x * x - 4 * y

                T1 = (x + Math.Sqrt(z)) / 2.0#
                T3 = (x - Math.Sqrt(z)) / 2.0#
                T4 = A1 / A0 - T1 - T3

            End If   '   4th order passive or ideal

        End If


        '   Order Poles Nicely
        If T3 < T4 Then
            x = T4
            T4 = T3
            T3 = x
        End If

        If T1 < T3 Then
            x = T3
            T3 = T1
            T1 = x
        End If

        If T3 < T4 Then
            x = T4
            T4 = T3
            T3 = x
        End If

        Filter.T1 = T1
        Filter.T2 = T2
        Filter.T3 = T3
        Filter.T4 = T4

        If Filter.Order > 2 Then
            Filter.T31 = T3 / T1
        Else
            Filter.T31 = 0
        End If
        If Filter.Order > 3 Then
            Filter.T43 = T4 / T3
        Else
            Filter.T43 = 0
        End If

        '   Calculate the Gain Margin and Routh Stability
        If (Filter.Order > 2) And (Filter.Type <> "Ideal NonComponent") Then
            x = (Filter.N / (Filter.Kpd * Filter.Kvco)) / (T2 * A2 - A3) ^ 2 * Math.Abs((T2 * A0 - A1) * (A2 * A1 - A0 * A3))
            Filter.GainMargin = 2 * Convert2dB(x)
        Else
            Filter.GainMargin = 1000
        End If

        '   Filter is Routh Stable if Condition below is met
        If (Filter.GainMargin > 0) And (T2 * A0 - A1 > 0) Then
            Filter.Stable = True
        Else
            Filter.Stable = False
        End If

    End Sub



End Module
