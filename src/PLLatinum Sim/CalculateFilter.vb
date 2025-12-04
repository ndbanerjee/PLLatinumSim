' PLLatinum Sim - PLL Simulation and Design Tool
' Copyright © 2025 Texas Instruments Incorporated - https://www.ti.com/
' SPDX-License-Identifier: MPL-2.0
' 
' This Source Code Form is subject to the terms of the Mozilla Public
' License, v. 2.0. If a copy of the MPL was not distributed with this
' file, You can obtain one at https://mozilla.org/MPL/2.0/.

Module CalculateFilter


    Public Function DesignFilter_2ndOrder(ByRef Filter As LoopFilter) As Integer
        Dim BW As Double, Phi As Double, Gamma As Double, x As Double, ForcedComponents As Integer
        Dim C1 As Double, C2 As Double, R1 As Double, R2 As Double
        Dim Kpd As Double, Kvco As Double, N As Double
        Dim T2 As Double, T1 As Double, A0 As Double
        Dim R1_Tol As Integer, R2_Tol As Integer, C1_Tol As Integer, C2_Tol As Integer
        Dim MinCapacitance As Double, MinResistance As Double

        '   Return Value                        Code
        '   ------------------------------      ----
        '   Design Failure                      1
        '   Design Not Supported                2
        '   Forced Components Restrict BW        4
        '   Forced Components Restrict Phi       8
        '   Forced Components Restrict Gamma     16
        '   VCOCap/MinHighCap Restrict BW       128
        '   MinHighCap Restriction Ignored      256

        '   Initialize Values
        DesignFilter_2ndOrder = 0
        Filter.R3 = 0
        Filter.R4 = 0
        Filter.C3 = 0
        Filter.C4 = 0
        Filter.A2 = 0
        Filter.A3 = 0
        Filter.T3 = 0
        Filter.T4 = 0
        MinCapacitance = 0.000000000000001
        MinResistance = 0.00001


        If (Filter.Type <> "Ideal NonComponent") Then
            '   For all filters
            '   -   No Components or All Components always allowed
            '   Active A filters
            '   -   R2, C2:                 Can restrict up to one
            '   -   R1, C1:                 Can always restrict up to one.  Can restrict both only in 2nd order filter where neither R2 or C2 is restricted
            '   Passive Filters
            '   -   C1, C2, R2              Can restrict exactly one of these if no other components are restricted
            '   Active B & C Filters
            '   -   C1, C2, R2              Can restrict up to one

            '   Count Forced Components
            ForcedComponents = 0
            If (2 = Filter.R1_Restrict) And (Filter.Type = "Active Type A") Then
                ForcedComponents = ForcedComponents + 1
            End If
            If (2 = Filter.R2_Restrict) Then
                ForcedComponents = ForcedComponents + 1
            End If
            If (2 = Filter.C1_Restrict) Then
                ForcedComponents = ForcedComponents + 1
                Filter.MinHighOrderCap = Filter.C1 * 0.000000001
            End If
            If (2 = Filter.C2_Restrict) Then
                ForcedComponents = ForcedComponents + 1
            End If

            '   Return if Fully Forced or Design Not Supported
            If (4 = ForcedComponents) Then
                '   Active A Fully Forced
                DesignFilter_2ndOrder = 0
                Exit Function
            ElseIf (3 = ForcedComponents) Then
                If (Filter.Type = "Active Type A") Then
                    DesignFilter_2ndOrder = 2
                    Exit Function
                Else
                    DesignFilter_2ndOrder = 0
                    If (Filter.C1 < Filter.MinHighOrderCap * 0.9999) And (Filter.Type = "Passive") Then
                        DesignFilter_2ndOrder = DesignFilter_2ndOrder + 256
                    End If
                    Exit Function
                End If
            ElseIf (2 = ForcedComponents) Then
                If (Filter.Type = "Passive") Then
                    DesignFilter_2ndOrder = 2
                    Exit Function
                Else
                    If (2 = Filter.C2_Restrict) And (2 = Filter.R2_Restrict) Then
                        DesignFilter_2ndOrder = 2
                        Exit Function
                    End If
                End If
            End If

            '   Return Illegal Forced Values
            If (2 = Filter.C1_Restrict) Then
                If (Filter.Type = "Passive") And (Filter.C1 + Filter.VCOCap < MinCapacitance) Then
                    DesignFilter_2ndOrder = 1
                    Exit Function
                End If

                If (Filter.Type <> "Passive") And (Filter.C1 < MinCapacitance) Then
                    DesignFilter_2ndOrder = 1
                    Exit Function
                End If

            End If

            If (2 = Filter.C2_Restrict) And (Filter.C2 < MinCapacitance) Then
                DesignFilter_2ndOrder = 1
                Exit Function
            End If

            If (2 = Filter.R1_Restrict) And (Filter.R1 < MinResistance) Then
                DesignFilter_2ndOrder = 1
                Exit Function
            End If

            If (2 = Filter.R2_Restrict) And (Filter.R2 < MinResistance) Then
                DesignFilter_2ndOrder = 1
                Exit Function
            End If

        End If

        '   Calculate Design Parameters
        Phi = Filter.Phi * Math.PI / 180
        BW = Filter.BW * 1000 * 2 * Math.PI
        Kpd = Filter.Kpd
        Kvco = Filter.Kvco * Filter.AmpGain
        N = Filter.N
        Gamma = Filter.Gamma

        '   Calculate Time Constants by solving Phi =180+ atan(wc*T2)-atan(wc*T1)
        x = (Math.Sqrt(((1 + Gamma) * Math.Tan(Phi)) ^ 2 + 4 * Gamma) - (1 + Gamma) * Math.Tan(Phi)) / 2
        T1 = x / BW
        T2 = Gamma / (x * BW)

        'Calculate Total Capacitance (A0)
        A0 = Kpd * Kvco / (BW ^ 2 * N) * Math.Sqrt(1 + (BW * T2) ^ 2) / (Math.Sqrt(1 + (BW * T1) ^ 2))

        If Filter.Type = "Ideal NonComponent" Then
            Filter.A0 = A0
            Filter.A1 = A0 * T1
            Filter.T1 = T1
            Filter.T2 = T2

            Filter.C1 = Filter.A1
            Filter.C2 = Filter.A2

            Filter.R1 = Filter.T2
            Filter.R2 = 0

            Return 0
        ElseIf Filter.Type = "Passive" Then
            C1 = A0 * T1 / T2
            C2 = A0 - C1
            R2 = T2 / C2

            If ForcedComponents = 0 Then
                If (C1 < Filter.VCOCap + Filter.MinHighOrderCap) Then
                    '   x is the ratio of the new (smaller) bandwidth to the original (wider) bandwidth
                    DesignFilter_2ndOrder = 128
                    x = Math.Sqrt(C1 / (Filter.VCOCap + Filter.MinHighOrderCap))
                    Filter.BW = Filter.BW * x
                    C1 = C1 / x ^ 2
                    C2 = C2 / x ^ 2
                    R2 = R2 * x

                    A0 = A0 / x ^ 2
                    T1 = T1 / x
                    T2 = T2 / x

                End If
            ElseIf ForcedComponents = 1 Then
                DesignFilter_2ndOrder = 4
                x = Math.Sqrt(0.25 * (1.0# + Gamma) ^ 2 * (Math.Tan(Phi)) ^ 2 + Gamma) - (1.0# + Gamma) * Math.Tan(Phi) / 2
                If (2 = Filter.R2_Restrict) Then
                    R2 = Filter.R2
                    BW = Kpd * Kvco * Filter.R2 * (Gamma - x * x) * x / (N * Gamma * Gamma * Math.Sqrt(1.0# + x * x)) * Math.Sqrt(1.0# + (Gamma / x) ^ 2)
                    T2 = Gamma / (BW * x)
                    C2 = T2 / Filter.R2
                    C1 = C2 / (Gamma / (x * x) - 1)
                ElseIf (2 = Filter.C1_Restrict) Then
                    C1 = Filter.C1 + Filter.VCOCap
                    C2 = C1 * (Gamma / (x * x) - 1)
                    BW = Math.Sqrt(Kpd * Kvco * x * x * Math.Sqrt(1 + (Gamma / x) ^ 2) / (N * C1 * Gamma * Math.Sqrt(1 + x * x)))
                    T2 = Gamma / (BW * x)
                    R2 = T2 / C2
                ElseIf (2 = Filter.C2_Restrict) Then
                    C2 = Filter.C2
                    C1 = Filter.C2 / (Gamma / (x * x) - 1)
                    BW = Math.Sqrt(Kpd * Kvco * x * x * Math.Sqrt(1 + (Gamma / x) ^ 2) / (N * C1 * Gamma * Math.Sqrt(1 + x * x)))
                    T2 = Gamma / (BW * x)
                    R2 = T2 / Filter.C2
                End If
            End If

        ElseIf Filter.Type = "Active Type A" Then
            C2 = A0
            R2 = T2 / A0
            R1 = R2 * 10
            C1 = T1 / R1

            '   Now Force Components
            If (2 = Filter.R1_Restrict) And (2 = Filter.C1_Restrict) Then
                DesignFilter_2ndOrder = DesignFilter_2ndOrder Or 4

                R1 = Filter.R1
                C1 = Filter.C1

                T1 = Filter.R1 * Filter.C1
                x = (Math.Sqrt(((1 + Gamma) * Math.Tan(Phi)) ^ 2 + 4 * Gamma) - (1 + Gamma) * Math.Tan(Phi)) / 2
                BW = x / T1

                T2 = Gamma / (x * BW)
                A0 = Kpd * Kvco / (BW ^ 2 * N) * Math.Sqrt(1 + (BW * T2) ^ 2) / (Math.Sqrt(1 + (BW * T1) ^ 2))
                C2 = A0
                R2 = T2 / C2

            ElseIf (2 = Filter.C2_Restrict) Then
                DesignFilter_2ndOrder = DesignFilter_2ndOrder Or 4

                C2 = Filter.C2

                x = (Math.Sqrt(((1 + Gamma) * Math.Tan(Phi)) ^ 2 + 4 * Gamma) - (1 + Gamma) * Math.Tan(Phi)) / 2
                BW = BW * Math.Sqrt(A0 / Filter.C2)

                A0 = Filter.C2
                T1 = x / BW
                T2 = Gamma / (x * BW)

                R2 = T2 / A0

                If (2 = Filter.R1_Restrict) Then
                    R1 = Filter.R1
                    C1 = T1 / R1
                ElseIf (2 = Filter.C1_Restrict) Then
                    C1 = Filter.C1
                    R1 = T1 / C1
                Else
                    R1 = 10 * R2
                    C1 = T1 / R1
                End If
            ElseIf (2 = Filter.R2_Restrict) Then
                DesignFilter_2ndOrder = DesignFilter_2ndOrder Or 4

                BW = BW * (Filter.R2 / R2)

                R2 = Filter.R2

                x = (Math.Sqrt(((1 + Gamma) * Math.Tan(Phi)) ^ 2 + 4 * Gamma) - (1 + Gamma) * Math.Tan(Phi)) / 2

                T2 = Gamma / (BW * x)
                T1 = x / BW

                C2 = T2 / R2

                If (2 = Filter.R1_Restrict) Then
                    R1 = Filter.R1
                    C1 = T1 / R1
                ElseIf (2 = Filter.C1_Restrict) Then
                    C1 = Filter.C1
                    R1 = T1 / C1
                Else
                    C1 = C2 / 10
                    R1 = T1 / C1
                End If

            ElseIf (2 = Filter.R1_Restrict) Then
                R1 = Filter.R1
                C1 = T1 / Filter.R1
            ElseIf (2 = Filter.C1_Restrict) Then
                C1 = Filter.C1
                R1 = T1 / Filter.C1
            End If

        Else
            '   Active Type B & C Filters
            C1 = A0 * T1 / T2
            C2 = A0 - C1
            R2 = T2 / C2

            If ForcedComponents = 1 Then
                DesignFilter_2ndOrder = 4
                x = Math.Sqrt(0.25 * (1.0# + Gamma) ^ 2 * (Math.Tan(Phi)) ^ 2 + Gamma) - (1.0# + Gamma) * Math.Tan(Phi) / 2

                If (2 = Filter.R2_Restrict) Then
                    R2 = Filter.R2
                    BW = Kpd * Kvco * Filter.R2 * (Gamma - x * x) * x / (N * Gamma * Gamma * Math.Sqrt(1.0# + x * x)) * Math.Sqrt(1.0# + (Gamma / x) ^ 2)
                    T2 = Gamma / (BW * x)
                    C2 = T2 / Filter.R2
                    C1 = C2 / (Gamma / (x * x) - 1)
                ElseIf (2 = Filter.C1_Restrict) Then
                    C1 = Filter.C1
                    C2 = C1 * (Gamma / (x * x) - 1)
                    BW = Math.Sqrt(Kpd * Kvco * x * x * Math.Sqrt(1 + (Gamma / x) ^ 2) / (N * C1 * Gamma * Math.Sqrt(1 + x * x)))
                    T2 = Gamma / (BW * x)
                    R2 = T2 / C2
                ElseIf (2 = Filter.C2_Restrict) Then
                    C2 = Filter.C2
                    C1 = Filter.C2 / (Gamma / (x * x) - 1)
                    BW = Math.Sqrt(Kpd * Kvco * x * x * Math.Sqrt(1 + (Gamma / x) ^ 2) / (N * C1 * Gamma * Math.Sqrt(1 + x * x)))
                    T2 = Gamma / (BW * x)
                    R2 = T2 / Filter.C2
                End If
            End If

        End If

        '   Determine Component Tolerances
        R1_Tol = Filter.ResTol
        If (1 = Filter.R1_Restrict) Then R1_Tol = 0

        R2_Tol = Filter.ResTol
        If (1 = Filter.R2_Restrict) Then R2_Tol = 0

        C1_Tol = Filter.CapTol
        If (1 = Filter.C1_Restrict) Then C1_Tol = 0

        C2_Tol = Filter.CapTol
        If (1 = Filter.C2_Restrict) Then C2_Tol = 0

        '   Round for C2 and R2  (Same for All Filters)
        If (Filter.C2_Restrict < 2) Then
            Filter.C2 = RoundToStandardValue(C2, C2_Tol)
        End If

        '   Filter.C2 cannot be 0, or program will crash
        If (Filter.C2 < MinCapacitance) Then
            Return 1
        End If

        If (Filter.R2_Restrict < 2) Then
            Filter.R2 = RoundToStandardValue(R2 * C2 / Filter.C2, R2_Tol)
        End If

        '   Round C1 & R1 to Standard Values
        If (Filter.Type = "Active Type A") Then
            If (2 = Filter.R1_Restrict) And (Filter.C1_Restrict < 2) Then
                Filter.C1 = RoundToStandardValue(T1 / Filter.R1, C1_Tol)
            ElseIf (2 = Filter.C1_Restrict) And (Filter.R1_Restrict < 2) Then
                Filter.R1 = RoundToStandardValue(T1 / Filter.C1, R1_Tol)
            ElseIf (Filter.C1_Restrict < 1) And (Filter.R1_Restrict < 2) Then
                Filter.C1 = RoundToStandardValue(C1, C1_Tol)
                Filter.R1 = RoundToStandardValue(R1, R1_Tol)
            End If
        ElseIf (Filter.Type = "Passive") Then
            Filter.R1 = 0
            If (0 = Filter.C1_Restrict) Then
                Filter.C1 = RoundToStandardValue(C1 * Filter.C2 / C2 - Filter.VCOCap, C1_Tol)
                If Filter.C1 < 0 Then Filter.C1 = 0
            End If
        Else
            Filter.R1 = 0
            Filter.C1 = RoundToStandardValue(C1 * Filter.C2 / C2, C1_Tol)
        End If

        '   Assign Other Return Values
        If (Filter.C1 < Filter.MinHighOrderCap * 0.9999) And (Filter.Type = "Passive") Then
            DesignFilter_2ndOrder = DesignFilter_2ndOrder Or 256
        End If
        Filter.A0 = A0
        Filter.A1 = A0 * T1
        Filter.T1 = T1
        Filter.T2 = T2

    End Function
    Public Function DesignFilter_3rdOrder(ByRef Filter As LoopFilter) As Integer
        Dim T1 As Double, T2 As Double, T3 As Double, Phi As Double, Gamma As Double, BW As Double, T31 As Double
        Dim A0 As Double, A1 As Double, A2 As Double
        Dim Kpd As Double, Kvco As Double, N As Double
        Dim C1 As Double, C2 As Double, C3 As Double, R1 As Double, R2 As Double, R3 As Double
        Dim C1_Tol As Integer, C2_Tol As Integer, C3_Tol As Integer, R1_Tol As Integer, R2_Tol As Integer, R3_Tol As Integer
        Dim x As Double, y As Double, z As Double, k As Double, i As Integer
        Dim ForcedComponents As Integer, BWmax As Double, C3min As Double
        Dim T1pT3 As Double, T1tT3 As Double
        Dim p0 As New ComplexNumber, p1 As New ComplexNumber, p2 As New ComplexNumber, p3 As New ComplexNumber
        Dim MinCapacitance As Double, MinResistance As Double

        '   Return Value                            Code
        '   ------------------------------          ----
        '   Design Failure                          1
        '   Design Not Supported                    2
        '   Forced Components Restrict BW           4
        '   Forced Components Restrict Phi          8
        '   Forced Components Restrict Gamma        16
        '   Forced Components Restrict T3/T1        32
        '   Forced Components Restrict T4/T3        64
        '   VCOCap/MinHighCap Restrict BW           128
        '   Minimum High Order Capacitance Ignored  256

        '   Initialize Values
        DesignFilter_3rdOrder = 0
        Filter.C4 = 0
        Filter.R4 = 0
        Filter.T4 = 0
        Filter.A3 = 0
        MinCapacitance = 0.000000000000001
        MinResistance = 0.00001

        '   Transform to a degenerate 2nd order filter T3/T1=0, R3=0, or C3=0
        If ((2 = Filter.C3_Restrict) And (Filter.C3 + Filter.VCOCap < MinCapacitance)) Then
            Filter.Order = 2
            DesignFilter_3rdOrder = DesignFilter_2ndOrder(Filter)
            Exit Function
        ElseIf (2 = Filter.R3_Restrict) And (Filter.R3 < MinResistance) Then
            If 2 = Filter.C3_Restrict Then Filter.VCOCap = Filter.VCOCap + Filter.C3
            Filter.Order = 2
            DesignFilter_3rdOrder = DesignFilter_2ndOrder(Filter)
            Exit Function
        ElseIf Filter.T31 < 0.0001 Then
            Filter.Order = 2
            DesignFilter_3rdOrder = DesignFilter_2ndOrder(Filter)
            Exit Function
        End If

        '   Return Fully Forced or Not Supprted Designs
        If (Filter.Type <> "Ideal NonComponent") Then
            '   For all filters
            '   -   No Components or All Components always allowed
            '   
            '   Active A filters
            '   -   R2, C2:                 Can restrict only in 2nd order filter and only up to one
            '   -   R1, C1:                 Can always restrict up to one.  Can restrict both only in 2nd order filter where neither R2 or C2 is restricted
            '   -   R3, C3:                 Can restrict none, all, or up to one of these

            '   Active B & C Filters
            '   -   C1, C2, R2              Can restrict only in 2nd order filter and only up to one
            '   -   R3, C3:                 Can restrict none, all, or up to one of these

            '   Passive Filters
            '   -   C1, C2, R2              Can restrict exactly one of these if no other components are restricted
            '   -   R3, C3:                 Can restrict one or all of these only in the case that C1, C2, and R2 are not restricted

            '   Count Forced Components
            ForcedComponents = 0
            If (2 = Filter.R1_Restrict) And (Filter.Type = "Active Type A") Then
                ForcedComponents = ForcedComponents + 1
            End If
            If (2 = Filter.R2_Restrict) Then
                ForcedComponents = ForcedComponents + 1
            End If
            If (2 = Filter.R3_Restrict) Then
                ForcedComponents = ForcedComponents + 1
            End If
            If (2 = Filter.C1_Restrict) Then
                ForcedComponents = ForcedComponents + 1
            End If
            If (2 = Filter.C2_Restrict) Then
                ForcedComponents = ForcedComponents + 1
            End If
            If (2 = Filter.C3_Restrict) Then
                ForcedComponents = ForcedComponents + 1
            End If

            '   Return for Fully Forced or or Design Not Supported
            If Filter.Type = "Active Type A" Then
                If ForcedComponents = 6 Then
                    DesignFilter_3rdOrder = 4 + 8 + 16 + 32
                    If Filter.C3 > Filter.MinHighOrderCap * 0.9999 Then
                        DesignFilter_3rdOrder = DesignFilter_3rdOrder + 256
                    End If
                    Exit Function
                ElseIf (2 = Filter.R2_Restrict) Or (2 = Filter.C2_Restrict) Then
                    DesignFilter_3rdOrder = 2
                    Exit Function
                ElseIf (2 = Filter.R1_Restrict) And (2 = Filter.C1_Restrict) Then
                    DesignFilter_3rdOrder = 2 '
                    Exit Function
                End If
            Else
                If ForcedComponents = 5 Then
                    DesignFilter_3rdOrder = 4 + 8 + 16 + 32
                    If Filter.C3 > Filter.MinHighOrderCap * 0.9999 Then
                        DesignFilter_3rdOrder = DesignFilter_3rdOrder + 256
                    End If
                    Exit Function
                ElseIf ForcedComponents > 2 Then
                    DesignFilter_3rdOrder = 2
                    Exit Function
                ElseIf (2 = ForcedComponents) Then
                    If (Filter.R3_Restrict < 2) Or (Filter.C3_Restrict < 2) Then
                        DesignFilter_3rdOrder = 2
                        Exit Function
                    End If
                ElseIf (1 = ForcedComponents) Then
                    If Filter.Type <> "Passive" Then
                        If (Filter.R3_Restrict < 2) And (Filter.C3_Restrict < 2) Then
                            DesignFilter_3rdOrder = 2
                            Exit Function
                        End If
                    End If
                End If
            End If

            '   Return Illegal Forced Values
            If (2 = Filter.C2_Restrict) And (Filter.C2 < MinCapacitance) Then
                DesignFilter_3rdOrder = 1
                Exit Function
            End If

            If (2 = Filter.R1_Restrict) And (Filter.R1 < MinResistance) Then
                DesignFilter_3rdOrder = 1
                Exit Function
            End If

            If (2 = Filter.R2_Restrict) And (Filter.R2 < MinResistance) Then
                DesignFilter_3rdOrder = 1
                Exit Function
            End If
        End If

        '   Calculate Design Parameters
        BW = Filter.BW * 1000 * 2 * Math.PI
        Phi = Filter.Phi * Math.PI / 180
        Gamma = Filter.Gamma
        T31 = Filter.T31 / 100
        Kpd = Filter.Kpd
        Kvco = Filter.Kvco * Filter.AmpGain
        N = Filter.N

        If (Filter.C3_Restrict = 2) Then
            C3min = Filter.C3_Restrict + Filter.VCOCap
        Else
            C3min = Filter.MinHighOrderCap + Filter.VCOCap
        End If

        '   Calculate Time Constants by solving Phi - atan(wc*T2)-atan(wc*T3)-atan(wc*T4)=0
        x = (Math.Sqrt(((1 + Gamma) * Math.Tan(Phi)) ^ 2 + 4 * Gamma) - (1 + Gamma) * Math.Tan(Phi)) / (1 + T31) / 2
        y = x / 10
        z = 10 * x
        For i = 0 To 100
            x = (y + z) / 2
            '    Calculate Phase Margin Error,  for given value of wc*T1,x
            If (Phi - Math.Atan(Gamma / (1.0# + T31) / x) + Math.Atan(x) + Math.Atan(x * T31)) > 0 Then
                z = x
            Else
                y = x
            End If
        Next i

        T1 = x / BW
        T3 = T1 * T31
        T2 = Gamma / (x * BW) / (1.0# + T31)
        A0 = Kpd * Kvco / (BW ^ 2 * N) * Math.Sqrt(1 + (BW * T2) ^ 2) / (Math.Sqrt(1 + (BW * T1) ^ 2) * Math.Sqrt(1 + (BW * T3) ^ 2))

        If Filter.Type = "Ideal NonComponent" Then

            Filter.A0 = A0
            Filter.A1 = A0 * (T1 + T3)
            Filter.A2 = A0 * T1 * T3
            Filter.T1 = T1
            Filter.T2 = T2
            Filter.T3 = T3

            Filter.C1 = Filter.A0
            Filter.C2 = Filter.A1
            Filter.C3 = Filter.A2

            Filter.R1 = Filter.T1
            Filter.R2 = 0
            Filter.R3 = 0

            Return 0
        ElseIf Filter.Type = "Passive" Then

            A1 = A0 * (T1 + T3)
            A2 = A0 * T1 * T3

            C1 = A2 / (T2 ^ 2) * (1 + Math.Sqrt(1 + (T2 / A2) * (T2 * A0 - A1)))
            C3 = (-T2 ^ 2 * C1 ^ 2 + T2 * A1 * C1 - A2 * A0) / (T2 ^ 2 * C1 - A2)
            C2 = A0 - C1 - C3
            R2 = T2 / C2
            R3 = A2 / (C1 * C3 * T2)


            '   Readjust BW and components if C3 is less than this minimum value, y
            If (C3 < C3min) Then
                '   x is the ratio of the new (smaller) bandwidth to the original (wider) bandwidth
                x = Math.Sqrt(C3 / C3min)
                Filter.BW = Filter.BW * x
                C1 = C1 / x ^ 2
                C2 = C2 / x ^ 2
                C3 = C3 / x ^ 2
                R2 = R2 * x
                R3 = R3 * x
                A0 = A0 / x ^ 2
                A1 = A1 / x ^ 3
                A2 = A2 / x ^ 4
                T1 = T1 / x
                T2 = T2 / x
                T3 = T3 / x

                DesignFilter_3rdOrder = DesignFilter_3rdOrder Or 128
            End If

            If (1 = ForcedComponents) Then
                If (2 = Filter.C1_Restrict) Then

                    '   z is C3 capacitor ignoring constraints
                    z = (-T2 ^ 2 * Filter.C1 ^ 2 + T2 * A1 * Filter.C1 - A2 * A0) / (T2 ^ 2 * Filter.C1 - A2)

                    '   Try this value for z
                    If (z >= C3min) And (A0 - Filter.C1 - z > 0) Then
                        '   z makesC2 > 0
                        C3 = z
                        C2 = A0 - Filter.C1 - C3
                        R2 = T2 / C2
                        R3 = A2 / (Filter.C1 * C3 * T2)
                    Else
                        '   Scale Components
                        y = Math.Sqrt(C1 / Filter.C1)
                        C3 = C3 / y ^ 2
                        C2 = C2 / y ^ 2
                        R2 = R2 * y
                        R3 = R3 * y
                        A0 = A0 / y ^ 2
                        A1 = A1 / y ^ 3
                        A2 = A2 / y ^ 4
                        T1 = T1 / y
                        T2 = T2 / y
                        T3 = T3 / y
                        DesignFilter_3rdOrder = DesignFilter_3rdOrder Or 4
                    End If

                    C1 = Filter.C1

                    If (C3 < Filter.VCOCap) Then
                        DesignFilter_3rdOrder = 1
                        Exit Function
                    End If

                ElseIf (2 = Filter.C2_Restrict) Then

                    '   Calculate z = C1 and ensure z>0 and C3 = A0-z-filterC2>Min

                    z = A2 * Filter.C2 / (T2 * A1 + (Filter.C2 - A0) * T2 ^ 2 - A2)

                    If (z > 0) And (A0 - z - Filter.C2 >= C3min) Then
                        '   Constraints can be met
                        C1 = z
                        C2 = Filter.C2
                        R2 = T2 / Filter.C2
                        C3 = A0 - C1 - Filter.C2
                        R3 = A2 / (T2 * C1 * C3)
                    Else
                        '   Scale Components
                        y = Math.Sqrt(C2 / Filter.C2)
                        C3 = C3 / y ^ 2
                        C1 = C1 / y ^ 2
                        R2 = R2 * y
                        R3 = R3 * y
                        A0 = A0 / y ^ 2
                        A1 = A1 / y ^ 3
                        A2 = A2 / y ^ 4
                        T1 = T1 / y
                        T2 = T2 / y
                        T3 = T3 / y
                        DesignFilter_3rdOrder = DesignFilter_3rdOrder Or 4
                    End If

                    C2 = Filter.C2

                    If (C3 < Filter.VCOCap) Then
                        DesignFilter_3rdOrder = 1
                        Exit Function
                    End If


                ElseIf (2 = Filter.C3_Restrict) Then
                    C3 = Filter.C3 + Filter.VCOCap
                    x = (A1 - C3 * T2) ^ 2 - 4 * A2 * (A0 - C3)

                    If (x > -0.0000000000000001) And (A1 + x - C3 * T2 > 0) Then
                        C1 = (A1 - C3 * T2 + Math.Sqrt(Math.Abs(x))) / (2 * T2)
                    Else
                        DesignFilter_3rdOrder = 1
                        Exit Function
                    End If

                    C2 = A0 - C1 - C3
                    R2 = T2 / C2
                    R3 = A2 / (C1 * C3 * T2)

                ElseIf (2 = Filter.R2_Restrict) Then
                    '   x = A1 - T2 * (A0 - C2) - A2 / T2
                    '   C1 = A2 / T2 / (x/C2) = (A2/T2)*(C2/x) = A2*R2/(T2^2*x)
                    '   C3 = A0-C1-C2

                    x = A1 - T2 * (A0 - T2 / Filter.R2) - A2 / T2
                    z = A0 - A2 * Filter.R2 / (x * T2 ^ 2) - T2 / Filter.R2

                    If (x > 0) And (z >= C3min) Then
                        C1 = A2 * Filter.R2 / (x * T2 ^ 2)
                        C2 = T2 / Filter.R2
                        C3 = z
                        R2 = T2 / C2
                        R3 = A2 / T2 / C1 / C3
                    Else
                        '   Scale Components
                        y = Filter.R2 / R2
                        C1 = C1 / y ^ 2
                        C2 = C2 / y ^ 2
                        C3 = C3 / y ^ 2
                        R3 = R3 * y
                        A0 = A0 / y ^ 2
                        A1 = A1 / y ^ 3
                        A2 = A2 / y ^ 4
                        T1 = T1 / y
                        T2 = T2 / y
                        T3 = T3 / y
                        DesignFilter_3rdOrder = DesignFilter_3rdOrder Or 4
                    End If

                    R2 = Filter.R2

                    If (C3 < Filter.VCOCap) Then
                        DesignFilter_3rdOrder = 1
                        Exit Function
                    End If

                ElseIf (2 = Filter.R3_Restrict) Then

                    ' Multiply through by (T2 ^ 2 * Filter.R3) as term A0 gets too small if you don't.  Roots of this equation are possibilities for C1
                    Call PolyRoots(-A2, (A2 / Filter.R3 + A2 * A0 / T2) * (T2 ^ 2 * Filter.R3) / A2, -A1 * (T2 ^ 2 * Filter.R3) / A2, T2 * (T2 ^ 2 * Filter.R3) / A2, 0, p0, p1, p2, p3)

                    '   Choose x to be the smallest real root.  If we find one, make x that value, otherwise, assume it was not found
                    x = 1.0E+20

                    If (Math.Abs(p0.imag) < 0.0000000001 * Math.Abs(p0.real)) And (p0.real > 0) Then
                        y = A2 / (p0.real * T2 * Filter.R3) '   y=C3

                        If (y >= C3min) And (A0 - y - p0.real > 0) Then
                            x = p0.real
                        End If
                    End If

                    If (Math.Abs(p1.imag) < 0.0000000001 * Math.Abs(p1.real)) And (p1.real > 0) And (p1.real < x) Then
                        y = A2 / (p1.real * T2 * Filter.R3) '   y=C3

                        If (y >= C3min) And (A0 - y - p1.real > 0) Then
                            x = p1.real
                        End If
                    End If

                    If (Math.Abs(p2.imag) < 0.0000000001 * Math.Abs(p2.real)) And (p2.real > 0) And (p2.real < x) Then
                        y = A2 / (p2.real * T2 * Filter.R3) '   y=C3

                        If (y >= C3min) And (A0 - y - p2.real > 0) Then
                            x = p2.real
                        End If
                    End If

                    If (x > 1.0E+19) Then
                        '   None of the Poles worked, just scale components
                        y = Filter.R3 / R3
                        C1 = C1 / y ^ 2
                        C2 = C2 / y ^ 2
                        C3 = C3 / y ^ 2
                        R2 = R2 * y
                        A0 = A0 / y ^ 2
                        A1 = A1 / y ^ 3
                        A2 = A2 / y ^ 4
                        T1 = T1 / y
                        T2 = T2 / y
                        T3 = T3 / y
                        DesignFilter_3rdOrder = DesignFilter_3rdOrder Or 4
                    Else
                        C1 = x
                        C3 = A2 / (C2 * T2 * Filter.R3)
                        C2 = A0 - C1 - C3
                        R2 = R2 / C2
                    End If

                    R3 = Filter.R3

                    If (C3 < Filter.VCOCap) Then
                        DesignFilter_3rdOrder = 1
                        Exit Function
                    End If

                End If

            ElseIf (2 = ForcedComponents) Then
                If (2 = Filter.R3_Restrict) And (2 = Filter.C3_Restrict) Then
                    '   Only Passive Case of 2 forced components integrated is R3 and C3 forced
                    x = (1 + Gamma) ^ 2 * (Math.Tan(Phi)) ^ 2 + 4 * Gamma
                    x = Math.Sqrt(x)
                    k = (x - (1 + Gamma) * Math.Tan(Phi)) / 2

                    C3 = Filter.C3 + Filter.VCOCap
                    R3 = Filter.R3


                    A2 = -Gamma / (Filter.R3 * C3 * k)
                    A1 = -Kpd * Kvco / (N * C3 * k) * Math.Sqrt(k * k + Gamma * Gamma) / Math.Sqrt(1 + k * k)
                    A0 = Kpd * Kvco / (N * C3 * C3 * Filter.R3) * Math.Sqrt(k * k + Gamma * Gamma) / Math.Sqrt(1 + k * k)

                    Call PolyRoots(A0, A1, A2, 1, 0, p0, p1, p2, p3)

                    '   Choose x to be the smallest positive real root
                    x = 1.0E+20
                    If (p0.real > 0) And (Math.Abs(p0.imag) < 0.0000000001 * Math.Abs(p0.real)) Then
                        A0 = Kpd * Kvco / (p0.real * p0.real * N * k) * Math.Sqrt((k ^ 2 + Gamma ^ 2) / (1 + k ^ 2))

                        If (A0 > C3) Then
                            x = p0.real
                        End If
                    End If

                    If (p1.real > 0) And (p1.real < x) And (Math.Abs(p1.imag) < 0.0000000001 * Math.Abs(p1.real)) Then
                        A0 = Kpd * Kvco / (p1.real * p1.real * N * k) * Math.Sqrt((k ^ 2 + Gamma ^ 2) / (1 + k ^ 2))
                        If (A0 > C3) Then
                            x = p1.real
                        End If
                    End If

                    If (p2.real > 0) And (p1.real < x) And (Math.Abs(p2.imag) < 0.0000000001 * Math.Abs(p2.real)) Then
                        A0 = Kpd * Kvco / (p2.real * p2.real * N * k) * Math.Sqrt((k ^ 2 + Gamma ^ 2) / (1 + k ^ 2))
                        If (A0 > C3) Then
                            x = p2.real
                        End If
                    End If

                    '  Make Bandwidth Smaller if it is Greater than the limit, x
                    If (BW > x) Then
                        BW = x
                        DesignFilter_3rdOrder = DesignFilter_3rdOrder + 4
                        T1 = k / BW
                        T2 = Gamma / (BW * k)
                        C1 = 0
                        ' A0 = Kpd * Kvco / (BW * BW * N) * Math.Sqrt((1 + BW * BW * T2 * T2) / ((1 + BW * BW * T1 * T1) * (1 + BW * BW * T3 * T3)))
                        A0 = Kpd * Kvco / (BW * BW * N * k) * Math.Sqrt((k ^ 2 + Gamma ^ 2) / (1 + k ^ 2))
                        C2 = A0 - C3
                        R2 = T2 / C2
                    Else
                        T2 = Gamma / (BW * k)
                        T1pT3 = k / BW

                        A0 = BW ^ 4 * N * k * Filter.R3 * C3 ^ 2 * (T2 - Filter.R3 * C3) / (Kpd * Kvco * Math.Sqrt(k ^ 2 + Gamma ^ 2))
                        A1 = BW * k * Filter.R3 * C3 - (BW * Filter.R3 * C3) ^ 2


                        T1tT3 = ((A1 - A0 ^ 2 - A0 * Math.Sqrt(k ^ 2 * (1 - A0 ^ 2) + (A1 - 1) ^ 2)) / ((1 - A0 ^ 2) * BW ^ 2))

                        '   Here A0 is total capacitance, above, it was a constant for a polynomial
                        A0 = Filter.R3 * C3 ^ 2 * (T2 - Filter.R3 * C3) / (k * Filter.R3 * C3 / BW - T1tT3 - (Filter.R3 * C3) ^ 2)

                        '   If A0 is negative, try the other root of T1 and T3
                        If (A0 < 0) Then
                            T1tT3 = ((A1 - A0 ^ 2 + A0 * Math.Sqrt(k ^ 2 * (1 - A0 ^ 2) + (A1 - 1) ^ 2)) / ((1 - A0 ^ 2) * BW ^ 2))
                            A0 = Filter.R3 * C3 ^ 2 * (T2 - Filter.R3 * C3) / (k * Filter.R3 * C3 / BW - T1tT3 - (Filter.R3 * C3) ^ 2)
                        End If
                        C1 = A0 * T1tT3 / (Filter.R3 * C3 * T2)
                        C2 = A0 - C3 - C1
                        R2 = T2 / C2
                    End If

                    If (C1 < 0) Or (C2 < 0) Then
                        DesignFilter_3rdOrder = 1
                        Exit Function
                    End If
                End If
            End If


        Else
            '   Active A, B, & C Filters

            '   Do Pole for R3 and C3
            If (0 = Filter.C3_Restrict) And (0 = Filter.R3_Restrict) Then
                C3 = 0.000000001 + Filter.VCOCap
                If (C3 < Filter.MinHighOrderCap + Filter.VCOCap) Then
                    C3 = Filter.MinHighOrderCap + Filter.VCOCap
                End If
                R3 = T3 / C3
            ElseIf (2 = Filter.C3_Restrict) And (0 = Filter.R3_Restrict) Then
                C3 = Filter.C3 + Filter.VCOCap
                R3 = T3 / C3
            ElseIf (0 = Filter.C3_Restrict) And (2 = Filter.R3_Restrict) Then
                R3 = Filter.R3
                C3 = T3 / R3
            Else
                R3 = Filter.R3
                C3 = Filter.C3 + Filter.VCOCap

                '   Restrict T3/T1 Ratio
                DesignFilter_3rdOrder = DesignFilter_3rdOrder Or 32
                x = (1 + Gamma) ^ 2 * (Math.Tan(Phi)) ^ 2 + 4 * Gamma
                x = Math.Sqrt(x)
                k = (x - (1 + Gamma) * Math.Tan(Phi)) / 2
                C3 = Filter.C3 + Filter.VCOCap
                T3 = Filter.R3 * C3
                BWmax = k / T3
                If BW > BWmax Then
                    DesignFilter_3rdOrder = DesignFilter_3rdOrder Or 4
                    BW = BWmax
                End If
                T2 = Gamma / (BW * k)
                T1 = k / BW - T3
                If T1 < 0.00000000000001 Then
                    T1 = 0
                End If

                A0 = Kpd * Kvco / (BW ^ 2 * N) * Math.Sqrt(1 + (BW * T2) ^ 2) / (Math.Sqrt(1 + (BW * T1) ^ 2) * Math.Sqrt(1 + (BW * T3) ^ 2))

            End If

            '   Now Do C1, C2, and R2 in Accordance to filter type
            If (Filter.Type = "Active Type A") Then
                C2 = A0
                R2 = T2 / C2
                If 2 = Filter.R1_Restrict Then
                    C1 = T1 / Filter.R1
                ElseIf 2 = Filter.C1_Restrict Then
                    R1 = T1 / Filter.C1
                Else
                    R1 = R2
                    C1 = T1 / R1
                End If
            Else
                '   Type B or C
                C1 = A0 * T1 / T2
                C2 = A0 - C1
                R2 = T2 / C2
            End If

        End If


        '   Determine Component Tolerances
        R1_Tol = Filter.ResTol
        If (1 = Filter.R1_Restrict) Then R1_Tol = 0

        R2_Tol = Filter.ResTol
        If (1 = Filter.R2_Restrict) Then R2_Tol = 0

        R3_Tol = Filter.ResTol
        If (1 = Filter.R3_Restrict) Then R3_Tol = 0

        C1_Tol = Filter.CapTol
        If (1 = Filter.C1_Restrict) Then C1_Tol = 0

        C2_Tol = Filter.CapTol
        If (1 = Filter.C2_Restrict) Then C2_Tol = 0

        C3_Tol = Filter.CapTol
        If (1 = Filter.C3_Restrict) Then C3_Tol = 0

        '   Round for C2 and R2  (Same for All Filters)
        If (Filter.C2_Restrict < 2) Then
            Filter.C2 = RoundToStandardValue(C2, C2_Tol)

            If Filter.C2 < MinCapacitance Then
                DesignFilter_3rdOrder = 1
                Exit Function
            End If
        End If

        If (Filter.R2_Restrict < 2) Then
            Filter.R2 = RoundToStandardValue(R2 * C2 / Filter.C2, R2_Tol)
        End If

        If Filter.Type = "Passive" Then
            Filter.R1 = 0

            '   Round for C1
            x = (A1 - Filter.C2 * Filter.R2 * (A0 - Filter.C2) - A2 / (Filter.C2 * Filter.R2)) / Filter.C2

            If (Filter.C1_Restrict < 2) Then
                If (x > 0) Then
                    Filter.C1 = RoundToStandardValue(A2 / (x * Filter.C2 * Filter.R2), C2_Tol)
                Else
                    Filter.C1 = RoundToStandardValue(C1, C1_Tol)
                End If
            End If

            '   Round for C3
            If (Filter.C3_Restrict < 2) Then
                If (A0 - Filter.C1 - Filter.C2 > 0) And (x > 0) Then
                    Filter.C3 = RoundToStandardValue(A0 - Filter.C1 - Filter.C2 - Filter.VCOCap, C3_Tol)
                Else
                    Filter.C3 = RoundToStandardValue(C3 - Filter.VCOCap, C3_Tol)
                End If

            End If

            '   Round for R3
            If (Filter.R3_Restrict < 2) Then
                If x > 0 Then
                    Filter.R3 = RoundToStandardValue(R3 * C3 / (Filter.C3 + Filter.VCOCap), R3_Tol)
                Else
                    Filter.R3 = RoundToStandardValue(R3, R3_Tol)
                End If
            End If


        Else
            '   Active A, B, and C Filters

            '   Round for C1 and R1
            If (Filter.Type = "Active Type A") Then
                If (2 = Filter.R1_Restrict) And (Filter.C1_Restrict < 2) Then
                    Filter.C1 = RoundToStandardValue(T1 / Filter.R1, C1_Tol)
                ElseIf (2 = Filter.C1_Restrict) And (Filter.R1_Restrict < 2) Then
                    Filter.R1 = RoundToStandardValue(T1 / Filter.C1, R1_Tol)
                ElseIf (Filter.C1_Restrict < 1) And (Filter.R1_Restrict < 2) Then
                    Filter.C1 = RoundToStandardValue(C1, C1_Tol)
                    If Filter.C1 < MinCapacitance Then
                        Filter.C1 = 0
                        Filter.R1 = 0
                    Else
                        Filter.R1 = RoundToStandardValue(T1 / C1, R1_Tol)
                    End If

                End If
            Else
                Filter.R1 = 0
                Filter.C1 = RoundToStandardValue(C1 / C2 * Filter.C2, C1_Tol)
            End If

            '   Round for C3
            If (Filter.C3_Restrict < 2) Then
                Filter.C3 = RoundToStandardValue(C3 - Filter.VCOCap, C3_Tol)
            End If

            '   Round for R3
            If (Filter.R3_Restrict < 2) Then
                If Filter.C3 > 0.000000000000001 Then
                    Filter.R3 = RoundToStandardValue(R3 * C3 / (Filter.C3 + Filter.VCOCap), R3_Tol)
                Else
                    Filter.R3 = RoundToStandardValue(R3, R3_Tol)
                End If
            End If


        End If

        '   If Min C3 is violated, display warning
        If (Filter.C3 < Filter.MinHighOrderCap * 0.9999) Then
            DesignFilter_3rdOrder = DesignFilter_3rdOrder Or 256
        End If

        Filter.A0 = A0
        Filter.A1 = A0 * (T1 + T3)
        Filter.A2 = A0 * (T1 * T3)
        Filter.T1 = T1
        Filter.T2 = T2
        Filter.T3 = T3

    End Function
    Public Function DesignFilter_4thOrder(ByRef Filter As LoopFilter) As Integer
        Dim T1 As Double, T2 As Double, T3 As Double, T4 As Double, Phi As Double, Gamma As Double, T31 As Double, T43 As Double, BW As Double
        Dim A0 As Double, A1 As Double, A2 As Double, A3 As Double, Kpd As Double, Kvco As Double

        Dim i As Integer, C1 As Double, C2 As Double, C3 As Double, C4 As Double, R1 As Double, R2 As Double, R3 As Double, R4 As Double
        Dim C1_Tol As Integer, C2_Tol As Integer, C3_Tol As Integer, C4_Tol As Integer, R1_Tol As Integer, R2_Tol As Integer, R3_Tol As Integer, R4_Tol As Integer
        Dim x As Double, y As Double, z As Double, k As Double, a As Double, b As Double, c As Double

        Dim a1T3 As Double, a1T4 As Double, a2T3 As Double, a2T4 As Double, ForcedComponents As Integer

        Dim s As ComplexNumber, L As ComplexNumber, T As ComplexNumber, p0 As ComplexNumber, p1 As ComplexNumber, p2 As ComplexNumber, p3 As ComplexNumber, R3_Equiv As Double, C3_Equiv As Double
        Dim Filter3rdOrderIntegrated As LoopFilter
        Dim C4min As Double, MinCapacitance As Double, MinResistance As Double

        '   Return Value                            Code
        '   ------------------------------          ----
        '   Design Failure                          1
        '   Design Not Supported                    2
        '   Forced Components Restrict BW           4
        '   Forced Components Restrict Phi          8
        '   Forced Components Restrict Gamma        16
        '   Forced Components Restrict T3/T1        32
        '   Forced Components Restrict T4/T3        64
        '   VCOCap/MinHighCap Restrict BW           128
        '   Minimum High Order Capacitance Ignored  256

        '   Initialize Return Value
        DesignFilter_4thOrder = 0
        MinCapacitance = 0.000000000000001
        MinResistance = 0.00001

        '   Design as 3rd Order if T43 is zero or R4 or C4 is forced to zero
        If Filter.T43 < 0.0001 Then
            Filter.Order = 3
            DesignFilter_4thOrder = DesignFilter_3rdOrder(Filter)
            Exit Function
        ElseIf (2 = Filter.C4_Restrict) And (Filter.C4 + Filter.VCOCap < MinCapacitance) Then
            Filter.Order = 3
            DesignFilter_4thOrder = DesignFilter_3rdOrder(Filter)
            Exit Function
        ElseIf (2 = Filter.R4_Restrict) And (Filter.R4 < MinResistance) Then
            Filter.Order = 3
            If 2 = Filter.C4_Restrict Then Filter.VCOCap = Filter.VCOCap + Filter.C4
            DesignFilter_4thOrder = DesignFilter_3rdOrder(Filter)
            Exit Function
        End If


        '   Return Fully Forced or Not Supprted Designs
        If (Filter.Type <> "Ideal NonComponent") Then
            '   For all filters
            '   -   No Components or All Components always allowed
            '   
            '   Active A filters
            '   -   R2, C2:                 Can restrict only in 2nd order filter and only up to one
            '   -   R1, C1:                 Can always restrict up to one.  Can restrict both only in 2nd order filter where neither R2 or C2 is restricted
            '   -   R3, C3, R4, C4:         Can restrict none, all, or up to one of these

            '   Active B & C Filters
            '   -   C1, C2, R2              Can restrict only in 2nd order filter and only up to one
            '   -   R3, C3, R4, C4:         Can restrict none, all, or up to one of these

            '   Passive Filters
            '   -   C1, C2, R2              Can restrict exactly one of these if no other components are restricted
            '   -   R3, C3, R4, C4:         Can restrict one or all of these only in the case that C1, C2, and R2 are not restricted

            '   Count Forced Components
            ForcedComponents = 0
            If (2 = Filter.R1_Restrict) And (Filter.Type = "Active Type A") Then
                ForcedComponents = ForcedComponents + 1
            End If
            If (2 = Filter.R2_Restrict) Then
                ForcedComponents = ForcedComponents + 1
            End If
            If (2 = Filter.R3_Restrict) Then
                ForcedComponents = ForcedComponents + 1
            End If
            If (2 = Filter.C1_Restrict) Then
                ForcedComponents = ForcedComponents + 1
            End If
            If (2 = Filter.C2_Restrict) Then
                ForcedComponents = ForcedComponents + 1
            End If
            If (2 = Filter.C3_Restrict) Then
                ForcedComponents = ForcedComponents + 1
            End If

            '   Count Forced Components
            ForcedComponents = 0
            If (2 = Filter.R1_Restrict) And (Filter.Type = "Active Type A") Then
                ForcedComponents = ForcedComponents + 1
            End If
            If (2 = Filter.R2_Restrict) Then
                ForcedComponents = ForcedComponents + 1
            End If
            If (2 = Filter.R3_Restrict) Then
                ForcedComponents = ForcedComponents + 1
            End If
            If (2 = Filter.R4_Restrict) Then
                ForcedComponents = ForcedComponents + 1
            End If
            If (2 = Filter.C1_Restrict) Then
                ForcedComponents = ForcedComponents + 1
            End If
            If (2 = Filter.C2_Restrict) Then
                ForcedComponents = ForcedComponents + 1
            End If
            If (2 = Filter.C3_Restrict) Then
                ForcedComponents = ForcedComponents + 1
            End If
            If (2 = Filter.C4_Restrict) Then
                ForcedComponents = ForcedComponents + 1
            End If

            '   Return if Fully Forced or Design Not Supported
            If Filter.Type = "Active Type A" Then
                If (ForcedComponents = 8) Then
                    DesignFilter_4thOrder = 4 + 8 + 16 + 32
                    If (Filter.C4 < Filter.MinHighOrderCap * 0.9999) Then
                        DesignFilter_4thOrder = DesignFilter_4thOrder + 256
                    End If
                    Exit Function
                ElseIf (2 = Filter.R2_Restrict) Or (2 = Filter.C2_Restrict) Then
                    DesignFilter_4thOrder = 2
                    Exit Function
                ElseIf (2 = Filter.R1_Restrict) And (2 = Filter.C1_Restrict) Then
                    DesignFilter_4thOrder = 2
                    Exit Function
                ElseIf (ForcedComponents > 2) Then
                    If (Filter.R3_Restrict + Filter.R4_Restrict + Filter.C3_Restrict + Filter.C4_Restrict < 8) Then
                        DesignFilter_4thOrder = 2
                        Exit Function
                    End If
                ElseIf (ForcedComponents = 2) Then
                    If (Filter.R1_Restrict < 2) And (Filter.C1_Restrict < 2) Then
                        DesignFilter_4thOrder = 2
                        Exit Function
                    End If
                End If
            Else
                If ForcedComponents = 7 Then
                    DesignFilter_4thOrder = 4 + 8 + 16 + 32
                    If (Filter.C4 < Filter.MinHighOrderCap * 0.9999) Then
                        DesignFilter_4thOrder = DesignFilter_4thOrder + 256
                    End If
                    Exit Function
                ElseIf (ForcedComponents = 4) Then
                    If (Filter.R3_Restrict + Filter.R4_Restrict + Filter.C3_Restrict + Filter.C4_Restrict < 8) Then
                        DesignFilter_4thOrder = 2
                        Exit Function
                    End If
                ElseIf (ForcedComponents > 1) Then
                    DesignFilter_4thOrder = 2
                    Exit Function
                End If
            End If

            '   Return Illegal Forced Values
            If (2 = Filter.C2_Restrict) And (Filter.C2 < MinCapacitance) Then
                DesignFilter_4thOrder = 1
                Exit Function
            End If

            If (2 = Filter.R1_Restrict) And (Filter.R1 < MinResistance) Then
                DesignFilter_4thOrder = 1
                Exit Function
            End If

            If (2 = Filter.R2_Restrict) And (Filter.R2 < MinResistance) Then
                DesignFilter_4thOrder = 1
                Exit Function
            End If

        End If

        '   Calculate Design Parameters
        Phi = Filter.Phi * Math.PI / 180
        Gamma = Filter.Gamma
        T31 = Filter.T31 / 100
        T43 = Filter.T43 / 100
        BW = Filter.BW * 1000 * 2 * Math.PI
        Kpd = Filter.Kpd
        Kvco = Filter.Kvco * Filter.AmpGain
        If (2 = Filter.C4_Restrict) Then
            C4min = Filter.C4 + Filter.VCOCap
        Else
            C4min = Filter.MinHighOrderCap + Filter.VCOCap
        End If

        '   Calculate Time Constants by solving Phi - atan(wc*T2)-atan(wc*T3)-atan(wc*T4)=0
        x = (Math.Sqrt(((1 + Gamma) * Math.Tan(Phi)) ^ 2 + 4 * Gamma) - (1 + Gamma) * Math.Tan(Phi)) / (1 + T31 + T31 * T43) / 2

        y = x / 10
        z = 10 * x
        For i = 0 To 100
            x = (y + z) / 2
            '    Calculate Phase Margin Error for given value of wc*T1,x
            If (Phi - Math.Atan(Gamma / (1.0# + T31 + T43 * T31) / x) + Math.Atan(x) + Math.Atan(x * T31) + Math.Atan(x * T31 * T43)) > 0 Then
                z = x
            Else
                y = x
            End If
        Next i

        T1 = x / BW
        T3 = T1 * T31
        T4 = T3 * T43
        T2 = Gamma / (x * BW) / (1.0# + T31 + T43 * T31)

        'Calculate Total Capacitance (A0)
        A0 = Kpd * Kvco / (BW ^ 2 * Filter.N) * Math.Sqrt(1 + (BW * T2) ^ 2) / (Math.Sqrt(1 + (BW * T1) ^ 2) * Math.Sqrt(1 + (BW * T3) ^ 2) * Math.Sqrt(1 + (BW * T4) ^ 2))

        If Filter.Type = "Ideal NonComponent" Then
            Filter.A0 = A0
            Filter.A1 = A0 * (T1 + T3 + T4)
            Filter.A2 = A0 * (T1 * T3 + T1 * T4 + T3 * T4)
            Filter.A3 = A0 * T1 * T3 * T4
            Filter.T1 = T1
            Filter.T2 = T2
            Filter.T3 = T3
            Filter.T4 = T4

            Filter.C1 = A0 * T1 / T2
            Filter.C2 = A0 - Filter.C1
            Filter.C3 = 0.000000001
            Filter.C4 = 0.000000001

            Filter.R1 = 0
            Filter.R2 = T2 / Filter.C2
            Filter.R3 = T3 / Filter.C3
            Filter.R4 = T4 / Filter.C4

            Return 0
        ElseIf Filter.Type = "Passive" Then
            If (ForcedComponents < 2) Then
                '   Calculate A1 and A2 according to Pole T3
                a1T3 = A0 * (T1 + T3)
                a2T3 = A0 * T1 * T3
                a1T4 = A0 * (T1 + T4)
                a2T4 = A0 * T1 * T4

                '   C1 Calculation
                x = a2T3 * (1.0# + Math.Sqrt(1.0# + (T2 / a2T3) * (T2 * A0 - a1T3))) / (T2 * T2)  '   C1 by pole T3
                a = a2T4 * (1.0# + Math.Sqrt(1.0# + (T2 / a2T4) * (T2 * A0 - a1T4))) / (T2 * T2)  '   C1 by pole T4
                C1 = (x + a) / 2

                '   Intermediate Calculation for C3, but not the final C3
                y = (-T2 ^ 2 * x ^ 2 + T2 * a1T3 * x - a2T3 * A0) / (T2 ^ 2 * x - a2T3)  '   C3 by pole T3
                b = (-T2 ^ 2 * a ^ 2 + T2 * a1T4 * a - a2T4 * A0) / (T2 ^ 2 * a - a2T4)  '   C3 by pole T4

                '   R3 Calculation
                z = a2T3 / (x * y * T2) '   R3 by Pole T3
                c = a2T4 / (a * b * T2) '   R3 byPole T4
                R3 = (z + c) / 2

                '   Now Calculate C2,C3, C4, R2, and R4 with full coefficients
                A3 = A0 * T1 * T3 * T4
                A2 = A0 * (T1 * T3 + T3 * T4 + T1 * T4)
                A1 = A0 * (T1 + T3 + T4)

                '   Calculate C2
                x = A2 / A3 - 1.0# / T2 - 1.0# / (C1 * R3) - (A0 - C1) * T2 * R3 * C1 / A3
                y = A1 - T2 * A0 - A3 / (T2 * R3 * C1) - (A0 - C1) * R3 * C1

                a = A3 / (T2 * T2 * C1 * C1)
                b = T2 + R3 * (C1 - A0) + A3 / (T2 * C1) * (1.0# / T2 - x)
                c = y - x * A3 / T2
                C2 = (-b + Math.Sqrt(b * b - 4 * a * c)) / (2 * a)

                '  Calculate other Components
                C3 = T2 * A3 * C1 / (R3 * (x * T2 * A3 * C1 - C2 * (A3 - R3 * T2 * T2 * C1 * C1)))
                C4 = A0 - C1 - C2 - C3
                R2 = T2 / C2
                R4 = A3 / (T2 * R3 * C1 * C3 * C4)

                '   If C4 is too small, then rescale all coefficients
                If (C4 < C4min) Then
                    '   x is the ratio of the new (smaller) bandwidth to the original (wider) bandwidth
                    DesignFilter_4thOrder = DesignFilter_4thOrder + 128

                    x = Math.Sqrt(C4 / C4min)
                    Filter.BW = Filter.BW * x
                    C1 = C1 / x ^ 2
                    C2 = C2 / x ^ 2
                    C3 = C3 / x ^ 2
                    C4 = C4 / x ^ 2
                    R2 = R2 * x
                    R3 = R3 * x
                    R4 = R4 * x
                    A0 = A0 / x ^ 2
                    A1 = A1 / x ^ 3
                    A2 = A2 / x ^ 4
                    A3 = A3 / x ^ 5
                    T1 = T1 / x
                    T2 = T2 / x
                    T3 = T3 / x
                    T4 = T4 / x
                End If

                If (1 = ForcedComponents) Then
                    If (2 = Filter.C1_Restrict) Then
                        y = Math.Sqrt(C1 / Filter.C1)
                    ElseIf (2 = Filter.C2_Restrict) Then
                        y = Math.Sqrt(C2 / Filter.C2)
                    ElseIf (2 = Filter.C3_Restrict) Then
                        y = Math.Sqrt(C3 / Filter.C3)
                    ElseIf (2 = Filter.C4_Restrict) Then
                        y = Math.Sqrt(C4 / (Filter.C4 + Filter.VCOCap))
                    ElseIf (2 = Filter.R2_Restrict) Then
                        y = Filter.R2 / R2
                    ElseIf (2 = Filter.R3_Restrict) Then
                        y = Filter.R3 / R3
                    ElseIf (2 = Filter.R4_Restrict) Then
                        y = Filter.R4 / R4
                    End If

                    C1 = C1 / y ^ 2
                    C2 = C2 / y ^ 2
                    C3 = C3 / y ^ 2
                    C4 = C4 / y ^ 2
                    R2 = R2 * y
                    R3 = R3 * y
                    R4 = R4 * y
                    A0 = A0 / y ^ 2
                    A1 = A1 / y ^ 3
                    A2 = A2 / y ^ 4
                    A3 = A3 / y ^ 5
                    T1 = T1 / y
                    T2 = T2 / y
                    T3 = T3 / y
                    T4 = T4 / y

                    If C4 < Filter.VCOCap Then
                        DesignFilter_4thOrder = 1
                        Exit Function
                    End If
                End If

            ElseIf (4 = ForcedComponents) And (2 = Filter.R3_Restrict) And (2 = Filter.R4_Restrict) And (2 = Filter.C3_Restrict) And (2 = Filter.C4_Restrict) Then
                '   R3, R4, C3, and C4 are integrated
                If (Filter.R3 < 0.0000000000001) Or (Filter.R4 < 0.0000000000001) Then
                    L.real = 0
                    L.imag = 0
                    T.real = 0
                    T.imag = 0
                    C3_Equiv = Filter.C3 + Filter.C4
                    R3_Equiv = Filter.R3 + Filter.R4
                Else
                    C4 = Filter.C4 + Filter.VCOCap
                    '   Transform to Third order Case
                    x = (1 + Gamma) ^ 2 * (Math.Tan(Phi)) ^ 2 + 4 * Gamma
                    x = Math.Sqrt(x)
                    k = (x - (1 + Gamma) * Math.Tan(Phi)) / 2

                    '   Have to fight VBA for complex.  Here's what I really mean
                    '  s = i*bw
                    '  L = R3 + (1.0 + s*R4*C4 ) / (s*C3 + s*C4 + s*s*R4*C4*C3);
                    '  T = 1.0 / (1.0 + s*(C3*R3 + C4*R4 + C4*R3) + s*s*(C3*C4*R3*R4));
                    '  C = -1.0/( BW*imag(L) );
                    '  R = real((1# / T - 1#) / (s * c))

                    '   Find L
                    s.real = -BW ^ 2 * Filter.R4 * C4 * Filter.C3
                    s.imag = BW * Filter.C3 + BW * C4
                    L.real = 1
                    L.imag = BW * Filter.R4 * C4
                    L = CDiv(L, s)
                    L.real = L.real + Filter.R3

                    '   Find T
                    T.real = 1 - BW ^ 2 * Filter.C3 * C4 * Filter.R3 * Filter.R4
                    T.imag = BW * Filter.C3 * Filter.R3 + BW * C4 * Filter.R4 + BW * C4 * Filter.R3
                    T = CInv(T)

                    '   Find Equivalent C3 for a 3rd Order Filter
                    C3_Equiv = -1 / (BW * L.imag)

                    '   Find R
                    s = CInv(T)
                    s.real = s.real - 1
                    R3_Equiv = s.imag / (BW * C3_Equiv)

                    '   Ensure the Maximum Loop Bandwidth is not Exceeded
                    A2 = -Gamma / (R3_Equiv * C3_Equiv * k)
                    A1 = -Kpd * Kvco / (Filter.N * C3_Equiv * k) * Math.Sqrt(k ^ 2 + Gamma ^ 2) / Math.Sqrt(1 + k ^ 2)
                    A0 = Kpd * Kvco / (Filter.N * C3_Equiv ^ 2 * R3_Equiv) * Math.Sqrt(k ^ 2 + Gamma ^ 2) / Math.Sqrt(1 + k ^ 2)

                    Call PolyRoots(A0, A1, A2, 1, 0, p0, p1, p2, p3)

                    '   Choose x to be smallest positive real root that yields A0>C3
                    x = 1.0E+20
                    If (p0.real > 0) And (Math.Abs(p0.imag) < 0.0000000001 * Math.Abs(p0.real)) Then
                        A0 = Kpd * Kvco / (p0.real * p0.real * Filter.N * k) * Math.Sqrt((k ^ 2 + Gamma ^ 2) / (1 + k ^ 2))
                        If (A0 > Filter.C3) Then
                            x = p0.real
                        End If
                    End If

                    If (p1.real > 0) And (p1.real < x) And (Math.Abs(p1.imag) < 0.0000000001 * Math.Abs(p1.real)) Then
                        A0 = Kpd * Kvco / (p1.real * p1.real * Filter.N * k) * Math.Sqrt((k ^ 2 + Gamma ^ 2) / (1 + k ^ 2))
                        If (A0 > Filter.C3) Then
                            x = p1.real
                        End If
                    End If

                    If (p2.real > 0) And (p1.real < x) And (Math.Abs(p2.imag) < 0.0000000001 * Math.Abs(p2.real)) Then
                        A0 = Kpd * Kvco / (p2.real * p2.real * Filter.N * k) * Math.Sqrt((k ^ 2 + Gamma ^ 2) / (1 + k ^ 2))
                        If (A0 > Filter.C3) Then
                            x = p2.real
                        End If
                    End If


                    '   Now redo the whole thing if bandwidth needs to be restricted
                    If (x < BW) Then
                        BW = x
                        DesignFilter_4thOrder = DesignFilter_4thOrder + 4

                        '   Transform to Third order Case
                        x = (1 + Gamma) ^ 2 * (Math.Tan(Phi)) ^ 2 + 4 * Gamma
                        x = Math.Sqrt(x)
                        k = (x - (1 + Gamma) * Math.Tan(Phi)) / 2

                        '   Have to fight VBA for complex.  Here's what I really mean
                        '  s = i*bw
                        '  L = R3 + (1.0 + s*R4*C4 ) / (s*C3 + s*C4 + s*s*R4*C4*C3);
                        '  T = 1.0 / (1.0 + s*(C3*R3 + C4*R4 + C4*R3) + s*s*(C3*C4*R3*R4));
                        '  C = -1.0/( BW*imag(L) );
                        '  R = real((1# / T - 1#) / (s * c))

                        '   Find L
                        s.real = -BW ^ 2 * Filter.R4 * C4 * Filter.C3
                        s.imag = BW * Filter.C3 + BW * C4
                        L.real = 1
                        L.imag = BW * Filter.R4 * C4
                        L = CDiv(L, s)
                        L.real = L.real + Filter.R3

                        '   Find T
                        T.real = 1 - BW ^ 2 * Filter.C3 * C4 * Filter.R3 * Filter.R4
                        T.imag = BW * Filter.C3 * Filter.R3 + BW * C4 * Filter.R4 + BW * C4 * Filter.R3
                        T = CInv(T)

                        '   Find C3_Equiv
                        C3_Equiv = -1 / (BW * L.imag)

                        '   Find R3_Equiv
                        s = CInv(T)
                        s.real = s.real - 1
                        R3_Equiv = s.imag / (BW * C3_Equiv)
                    End If
                End If

                Filter3rdOrderIntegrated = Filter
                Filter3rdOrderIntegrated.R3 = R3_Equiv
                Filter3rdOrderIntegrated.C3 = C3_Equiv
                Filter3rdOrderIntegrated.ResTol = 0
                Filter3rdOrderIntegrated.CapTol = 0
                Filter3rdOrderIntegrated.VCOCap = 0
                Filter3rdOrderIntegrated.MinHighOrderCap = 0

                Call DesignFilter_3rdOrder(Filter3rdOrderIntegrated)
                C1 = Filter3rdOrderIntegrated.C1
                C2 = Filter3rdOrderIntegrated.C2
                R2 = Filter3rdOrderIntegrated.R2
                A0 = C1 + C2 + C3_Equiv
            End If
        Else
            '   All Active Filters

            '   Count Forced Components just for 3rd and 4th Pole
            ForcedComponents = 0
            If (2 = Filter.R3_Restrict) Then
                ForcedComponents = ForcedComponents + 1
            End If

            If (2 = Filter.R4_Restrict) Then
                ForcedComponents = ForcedComponents + 1
            End If

            If (2 = Filter.C3_Restrict) Then
                ForcedComponents = ForcedComponents + 1
            End If

            If (2 = Filter.C4_Restrict) Then
                ForcedComponents = ForcedComponents + 1
            End If

            If (ForcedComponents < 2) Then
                '   This is an unrestricted filter and need to calculate poles.  Allow one or less integrated components.
                If (2 = Filter.R3_Restrict) Then
                    '   Find a = C3+C4
                    a = (T3 + T4) / (2 * Filter.R3)
                    ' C4 + b*c4 = a ->  C4 = a/(1+b)
                    b = (4 * T3 * T4 / (T3 - T4) ^ 2)
                    C4 = a / (1 + b)
                    C3 = a - C4

                    R3 = (T3 + T4) / (2 * (Filter.C3 + C4))
                    R4 = (T3 + T4) / (2 * C4)
                ElseIf (2 = Filter.R4_Restrict) Then
                    C4 = (T3 + T4) / (2 * Filter.R4)
                    C3 = C4 * 4 * T3 * T4 / (T3 - T4) ^ 2
                    R3 = (T3 + T4) / (2 * (C3 + C4))
                ElseIf (2 = Filter.C3_Restrict) Then
                    C4 = Filter.C3 / (4 * T3 * T4 / (T3 - T4) ^ 2)
                    R3 = (T3 + T4) / (2 * (Filter.C3 + C4))
                    R4 = (T3 + T4) / (2 * C4)
                ElseIf (2 = Filter.C4_Restrict) Then
                    C3 = (Filter.C4 + Filter.VCOCap) * 4 * T3 * T4 / (T3 - T4) ^ 2
                    R3 = (T3 + T4) / (2 * (C3 + Filter.C4 + Filter.VCOCap))
                    R4 = (T3 + T4) / (2 * (Filter.C4 + Filter.VCOCap))
                Else
                    C4 = 0.000000001
                    If C4 < C4min Then C4 = C4min
                    C3 = C4 * 4 * T3 * T4 / (T3 - T4) ^ 2
                    R3 = (T3 + T4) / (2 * (C3 + C4))
                    R4 = (T3 + T4) / (2 * C4)
                End If

            ElseIf (4 = ForcedComponents) Then
                DesignFilter_4thOrder = DesignFilter_4thOrder Or 96

                k = (Math.Sqrt((1 + Gamma) ^ 2 * (Math.Tan(Phi)) ^ 2 + 4 * Gamma) - (1 + Gamma) * Math.Tan(Phi)) / 2

                R3 = Filter.R3
                R4 = Filter.R4
                C3 = Filter.C3
                C4 = Filter.C4 + Filter.VCOCap

                x = C3 * R3 + C4 * R4 + C4 * R3
                y = C3 * C4 * R3 * R4

                T3 = (x + Math.Sqrt(x * x - 4 * y)) / 2
                T4 = (x - Math.Sqrt(x * x - 4 * y)) / 2

                If (BW > k / (T3 + T4)) Then
                    BW = k / (T3 + T4)
                    DesignFilter_4thOrder = DesignFilter_4thOrder + 4
                End If

                T2 = Gamma / (BW * k)
                T1 = k / BW - T3 - T4

                A0 = Kpd * Kvco / (BW ^ 2 * Filter.N) * Math.Sqrt(1 + (BW * T2) ^ 2) / (Math.Sqrt(1 + (BW * T1) ^ 2) * Math.Sqrt(1 + (BW * T3) ^ 2) * Math.Sqrt(1 + (BW * T4) ^ 2))

            End If

            If (Filter.Type = "Active Type A") Then
                C2 = A0
                R2 = T2 / C2
                If (2 = Filter.C1_Restrict) Then
                    R1 = T1 / Filter.C1
                ElseIf (2 = Filter.R1_Restrict) Then
                    C1 = T1 / Filter.R1
                Else
                    R1 = 10 * R2
                    C1 = T1 / R1
                End If
            Else
                C1 = A0 * T1 / T2
                C2 = A0 - C1
                R2 = T2 / C2
            End If

        End If

        '   Do Component Tolerances
        R1_Tol = Filter.ResTol
        If (1 = Filter.R1_Restrict) Then R1_Tol = 0

        R2_Tol = Filter.ResTol
        If (1 = Filter.R2_Restrict) Then R2_Tol = 0

        R3_Tol = Filter.ResTol
        If (1 = Filter.R3_Restrict) Then R3_Tol = 0

        R4_Tol = Filter.ResTol
        If (1 = Filter.R4_Restrict) Then R4_Tol = 0

        C1_Tol = Filter.CapTol
        If (1 = Filter.C1_Restrict) Then C1_Tol = 0

        C2_Tol = Filter.CapTol
        If (1 = Filter.C2_Restrict) Then C2_Tol = 0

        C3_Tol = Filter.CapTol
        If (1 = Filter.C3_Restrict) Then C3_Tol = 0

        C4_Tol = Filter.CapTol
        If (1 = Filter.C4_Restrict) Then C4_Tol = 0


        '   Round for C2, R2, C3, and C4 (Same for All Filters)
        If (Filter.C2_Restrict < 2) Then
            Filter.C2 = RoundToStandardValue(C2, C2_Tol)
            If Filter.C2 < MinCapacitance Then
                DesignFilter_4thOrder = 1
                Exit Function
            End If
        End If

        If (Filter.R2_Restrict < 2) Then
            Filter.R2 = RoundToStandardValue(R2 * C2 / Filter.C2, R2_Tol)
        End If

        If (Filter.C3_Restrict < 2) Then
            Filter.C3 = RoundToStandardValue(C3, C3_Tol)
        End If

        If (Filter.C4_Restrict < 2) Then
            Filter.C4 = RoundToStandardValue(C4 - Filter.VCOCap, C4_Tol)
        End If

        '   R3, R4, R1, and C1
        If (Filter.Type = "Passive") Then

            '   Avoid advanced rounding method for  R3 for filter R3 as filter coefficients higher than A0 have not been calculated
            If (Filter.R3_Restrict < 2) Then
                Filter.R3 = RoundToStandardValue(R3, R3_Tol)
            End If

            If (Filter.R4_Restrict < 2) Then
                Filter.R4 = RoundToStandardValue(R4, R3_Tol)
            End If

            Filter.R1 = 0

            If (Filter.C1_Restrict < 2) Then
                Filter.C1 = RoundToStandardValue(A0 - Filter.C2 - Filter.C3 - Filter.C4 - Filter.VCOCap, C1_Tol)
            End If
        Else

            If (Filter.R3_Restrict < 2) Then
                If (Filter.C3 < MinCapacitance) Then
                    Filter.R3 = RoundToStandardValue(R3, R3_Tol)
                Else
                    Filter.R3 = RoundToStandardValue(R3 * C3 / Filter.C3, R3_Tol)
                End If
            End If

            If (Filter.R4_Restrict < 2) Then
                If (Filter.C4 + Filter.VCOCap < MinCapacitance) Then
                    Filter.R4 = RoundToStandardValue(R4 * C4 / (Filter.C4 + Filter.VCOCap), R4_Tol)
                Else
                    Filter.R4 = RoundToStandardValue(R4, R4_Tol)
                End If
            End If

            If (Filter.Type = "Active Type A") Then
                If (2 = Filter.R1_Restrict) And (Filter.C1_Restrict < 2) Then
                    Filter.C1 = RoundToStandardValue(T1 / Filter.R1, C1_Tol)
                ElseIf (2 = Filter.C1_Restrict) And (Filter.R1_Restrict < 2) Then
                    Filter.R1 = RoundToStandardValue(T1 / Filter.C1, R1_Tol)
                ElseIf (Filter.C1_Restrict < 1) And (Filter.R1_Restrict < 2) Then
                    Filter.C1 = RoundToStandardValue(C1, C1_Tol)
                    If Filter.C1 < MinCapacitance Then
                        Filter.C1 = 0
                        Filter.R1 = 0
                    Else
                        Filter.R1 = RoundToStandardValue(T1 / C1, R1_Tol)
                    End If
                End If
            Else
                Filter.R1 = 0
                Filter.C1 = RoundToStandardValue(C1 / C2 * Filter.C2, C1_Tol)
            End If

        End If



        If Filter.C4 < Filter.MinHighOrderCap * 0.9999 Then
            DesignFilter_4thOrder = DesignFilter_4thOrder Or 256
        End If

        '   Note that for a ppassive filter with R3,R4,C3, and C4 forced, these could be off
        Filter.A0 = A0
        Filter.A1 = A0 * (T1 + T3 + T4)
        Filter.A2 = A0 * (T1 * T3 + T1 * T4 + T3 * T4)
        Filter.A3 = A0 * T1 * T3 * T4
        Filter.T1 = T1
        Filter.T2 = T2
        Filter.T3 = T3
        Filter.T4 = T4

    End Function

    Function RoundToStandardValue(Value As Double, Tolerance As Integer) As Double
        Dim Error1 As Double, Power As Integer, Factor As Double, StdVal(100) As Double
        Dim i As Integer, NumStdVal As Integer

        NumStdVal = 0
        RoundToStandardValue = Value

        If Value < 0.00000000000001 Then
            Return 0
        Else
            Power = Int(Math.Log(Value) / Math.Log(10.0#))
            Factor = Value / 10 ^ Power
        End If

        If 0 = Tolerance Then
            '   Try to clean up floating point error math
            Factor = Math.Round(Factor * 10000000) / 10000000
            RoundToStandardValue = Factor * 10 ^ Power
            Exit Function
        ElseIf Tolerance = 1 Then
            '   Standard EIA E96 Values
            NumStdVal = 96

            StdVal(1) = 1
            StdVal(2) = 1.02
            StdVal(3) = 1.05
            StdVal(4) = 1.07
            StdVal(5) = 1.1
            StdVal(6) = 1.13
            StdVal(7) = 1.15
            StdVal(8) = 1.18
            StdVal(9) = 1.21
            StdVal(10) = 1.24
            StdVal(11) = 1.27
            StdVal(12) = 1.3
            StdVal(13) = 1.33
            StdVal(14) = 1.37
            StdVal(15) = 1.4
            StdVal(16) = 1.43

            StdVal(17) = 1.47
            StdVal(18) = 1.5
            StdVal(19) = 1.54
            StdVal(20) = 1.58
            StdVal(21) = 1.62
            StdVal(22) = 1.65
            StdVal(23) = 1.69
            StdVal(24) = 1.74
            StdVal(25) = 1.78
            StdVal(26) = 1.82
            StdVal(27) = 1.87
            StdVal(28) = 1.91
            StdVal(29) = 1.96
            StdVal(30) = 2
            StdVal(31) = 2.05
            StdVal(32) = 2.1

            StdVal(33) = 2.15
            StdVal(34) = 2.21
            StdVal(35) = 2.26
            StdVal(36) = 2.32
            StdVal(37) = 2.37
            StdVal(38) = 2.43
            StdVal(39) = 2.49
            StdVal(40) = 2.55
            StdVal(41) = 2.61
            StdVal(42) = 2.67
            StdVal(43) = 2.74
            StdVal(44) = 2.8
            StdVal(45) = 2.87
            StdVal(46) = 2.94
            StdVal(47) = 3.01
            StdVal(48) = 3.09

            StdVal(49) = 3.16
            StdVal(50) = 3.24
            StdVal(51) = 3.32
            StdVal(52) = 3.4
            StdVal(53) = 3.48
            StdVal(54) = 3.57
            StdVal(55) = 3.65
            StdVal(56) = 3.74
            StdVal(57) = 3.83
            StdVal(58) = 3.92
            StdVal(59) = 4.02
            StdVal(60) = 4.12
            StdVal(61) = 4.22
            StdVal(62) = 4.32
            StdVal(63) = 4.42
            StdVal(64) = 4.53

            StdVal(65) = 4.64
            StdVal(66) = 4.75
            StdVal(67) = 4.87
            StdVal(68) = 4.99
            StdVal(69) = 5.11
            StdVal(70) = 5.23
            StdVal(71) = 5.36
            StdVal(72) = 5.49
            StdVal(73) = 5.62
            StdVal(74) = 5.76
            StdVal(75) = 5.9
            StdVal(76) = 6.04
            StdVal(77) = 6.19
            StdVal(78) = 6.34
            StdVal(79) = 6.49
            StdVal(80) = 6.65

            StdVal(81) = 6.81
            StdVal(82) = 6.98
            StdVal(83) = 7.15
            StdVal(84) = 7.32
            StdVal(85) = 7.5
            StdVal(86) = 7.68
            StdVal(87) = 7.87
            StdVal(88) = 8.06
            StdVal(89) = 8.25
            StdVal(90) = 8.45
            StdVal(91) = 8.66
            StdVal(92) = 8.87
            StdVal(93) = 9.09
            StdVal(94) = 9.31
            StdVal(95) = 9.53
            StdVal(96) = 9.76

        ElseIf Tolerance = 2 Then
            '   Standard EIA E48 Values
            NumStdVal = 48

            StdVal(1) = 1
            StdVal(2) = 1.05
            StdVal(3) = 1.1
            StdVal(4) = 1.15
            StdVal(5) = 1.21
            StdVal(6) = 1.27
            StdVal(7) = 1.33
            StdVal(8) = 1.4

            StdVal(9) = 1.47
            StdVal(10) = 1.54
            StdVal(11) = 1.62
            StdVal(12) = 1.69
            StdVal(13) = 1.78
            StdVal(14) = 1.87
            StdVal(15) = 1.96
            StdVal(16) = 2.05

            StdVal(17) = 2.15
            StdVal(18) = 2.26
            StdVal(19) = 2.37
            StdVal(20) = 2.49
            StdVal(21) = 2.61
            StdVal(22) = 2.74
            StdVal(23) = 2.87
            StdVal(24) = 3.01

            StdVal(25) = 3.16
            StdVal(26) = 3.32
            StdVal(27) = 3.48
            StdVal(28) = 3.65
            StdVal(29) = 3.83
            StdVal(30) = 4.02
            StdVal(31) = 4.22
            StdVal(32) = 4.42

            StdVal(33) = 4.64
            StdVal(34) = 4.87
            StdVal(35) = 5.11
            StdVal(36) = 5.36
            StdVal(37) = 5.62
            StdVal(38) = 5.9
            StdVal(39) = 6.19
            StdVal(40) = 6.49

            StdVal(41) = 6.81
            StdVal(42) = 7.15
            StdVal(43) = 7.5
            StdVal(44) = 7.87
            StdVal(45) = 8.25
            StdVal(46) = 8.66
            StdVal(47) = 9.09
            StdVal(48) = 9.53

        ElseIf Tolerance = 5 Then
            '   Standard EIA E24 Values
            NumStdVal = 24
            StdVal(1) = 1
            StdVal(2) = 1.1
            StdVal(3) = 1.2
            StdVal(4) = 1.3
            StdVal(5) = 1.5
            StdVal(6) = 1.6
            StdVal(7) = 1.8
            StdVal(8) = 2.0#
            StdVal(9) = 2.2
            StdVal(10) = 2.4
            StdVal(11) = 2.7
            StdVal(12) = 3.0#
            StdVal(13) = 3.3
            StdVal(14) = 3.6
            StdVal(15) = 3.9
            StdVal(16) = 4.3
            StdVal(17) = 4.7
            StdVal(18) = 5.1
            StdVal(19) = 5.6
            StdVal(20) = 6.2
            StdVal(21) = 6.8
            StdVal(22) = 7.5
            StdVal(23) = 8.2
            StdVal(24) = 9.1
        ElseIf Tolerance = 10 Then
            '   Standard EIA E12 Values
            NumStdVal = 12
            StdVal(1) = 1
            StdVal(2) = 1.2
            StdVal(3) = 1.5
            StdVal(4) = 1.8
            StdVal(5) = 2.2
            StdVal(6) = 2.7
            StdVal(7) = 3.3
            StdVal(8) = 3.9
            StdVal(9) = 4.7
            StdVal(10) = 5.6
            StdVal(11) = 6.8
            StdVal(12) = 8.2
        ElseIf Tolerance = 20 Then
            '   Standard EIA E6 Values
            NumStdVal = 6
            StdVal(1) = 1
            StdVal(2) = 1.5
            StdVal(3) = 2.2
            StdVal(4) = 3.3
            StdVal(5) = 4.7
            StdVal(6) = 6.8
        End If

        Error1 = 1000000000000.0#

        For i = 1 To NumStdVal
            If Math.Abs(Factor - StdVal(i)) < Error1 Then
                Error1 = Math.Abs(Factor - StdVal(i))
                RoundToStandardValue = StdVal(i) * 10 ^ Power
            End If
        Next i

    End Function

End Module