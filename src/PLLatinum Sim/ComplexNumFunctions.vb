' PLLatinum Sim - PLL Simulation and Design Tool
' Copyright © 2025 Texas Instruments Incorporated - https://www.ti.com/
' SPDX-License-Identifier: MPL-2.0
' 
' This Source Code Form is subject to the terms of the Mozilla Public
' License, v. 2.0. If a copy of the MPL was not distributed with this
' file, You can obtain one at https://mozilla.org/MPL/2.0/.

Public Module ComplexNumFunctions

    Public Structure ComplexNumber
        Public real As Double
        Public imag As Double
    End Structure
    Public Function Convert2dB(x As Double) As Double
        If x < 1.0E-30 Then
            Convert2dB = -1000
        Else
            Convert2dB = 10 * Math.Log(x) / Math.Log(10.0#)
        End If
    End Function
    Public Function CSqrt(ByRef z As ComplexNumber) As ComplexNumber
        Dim a As Double, b As Double

        a = z.real
        b = z.imag

        If Math.Abs(b) < 1.0E-30 Then
            If a < 0 Then
                CSqrt.imag = Math.Sqrt(-a)
                CSqrt.real = 0
            Else
                CSqrt.real = Math.Sqrt(a)
                CSqrt.imag = 0
            End If
        Else
            CSqrt.real = Math.Sqrt(Math.Sqrt(a ^ 2 + b ^ 2) + a) / Math.Sqrt(2)
            CSqrt.imag = Math.Sqrt(Math.Sqrt(a ^ 2 + b ^ 2) - a) / Math.Sqrt(2)
        End If

    End Function

    Public Function CReal(ByRef z As ComplexNumber) As Double
        ' Return real part
        CReal = z.real
    End Function
    Public Function CImag(ByRef z As ComplexNumber) As Double
        ' Return imaginary part
        CImag = z.imag
    End Function

    Public Function CAdd(ByRef Z1 As ComplexNumber, ByRef Z2 As ComplexNumber) As ComplexNumber
        ' Complex addition
        CAdd.real = Z1.real + Z2.real
        CAdd.imag = Z1.imag + Z2.imag
    End Function

    Public Function CAddR(ByRef z As ComplexNumber, ByVal R As Double) As ComplexNumber
        ' Add real number to complex number
        CAddR.real = z.real + R
        CAddR.imag = z.imag
    End Function

    Public Function CRAdd(ByVal R As Double, ByRef z As ComplexNumber) As ComplexNumber
        ' Add complex number to real number
        CRAdd.real = z.real + R
        CRAdd.imag = z.imag
    End Function

    Public Function CSub(ByRef Z1 As ComplexNumber, ByRef Z2 As ComplexNumber) As ComplexNumber
        ' Complex substraction
        CSub.real = Z1.real - Z2.real
        CSub.imag = Z1.imag - Z2.imag
    End Function

    Public Function CSubR(ByRef z As ComplexNumber, ByVal R As Double) As ComplexNumber
        ' Substract real number from complex number
        CSubR.real = z.real - R
        CSubR.imag = z.imag
    End Function

    Public Function CRSub(ByVal R As Double, ByRef z As ComplexNumber) As ComplexNumber
        ' Substract complex number from real number
        CRSub.real = R - z.real
        CRSub.imag = -z.imag
    End Function

    Public Function CMult(ByRef Z1 As ComplexNumber, ByRef Z2 As ComplexNumber) As ComplexNumber
        ' Complex multiplication
        CMult.real = Z1.real * Z2.real - Z1.imag * Z2.imag
        CMult.imag = Z1.real * Z2.imag + Z1.imag * Z2.real
    End Function

    Public Function CMultR(ByRef z As ComplexNumber, ByVal R As Double) As ComplexNumber
        ' Multiplicate complex number with real number
        CMultR.real = z.real * R
        CMultR.imag = z.imag * R

    End Function

    Public Function CRMult(ByVal R As Double, ByRef z As ComplexNumber) As ComplexNumber
        ' Multiplicate real number with complex number
        CRMult.real = R * z.real
        CRMult.imag = R * z.imag
    End Function

    Public Function CDiv(ByRef Z1 As ComplexNumber, ByRef Z2 As ComplexNumber) As ComplexNumber
        ' Complex division

        ' doing it this way may avoid overflow/underflow and is a LOT faster ...
        Dim Ratio As Double
        Dim denom As Double

        If Math.Abs(Z2.imag) < Math.Abs(Z2.real) Then
            Ratio = Z2.imag / Z2.real
            denom = Z2.real + Z2.imag * Ratio
            CDiv.real = (Z1.real + Z1.imag * Ratio) / denom
            CDiv.imag = (Z1.imag - Z1.real * Ratio) / denom
        Else
            Ratio = Z2.real / Z2.imag
            denom = Z2.imag + Z2.real * Ratio
            CDiv.real = (Z1.imag + Z1.real * Ratio) / denom
            CDiv.imag = (-Z1.real + Z1.imag * Ratio) / denom
        End If

    End Function

    Public Function CDivR(ByRef z As ComplexNumber, ByVal R As Double) As ComplexNumber
        CDivR.real = z.real / R
        CDivR.imag = z.imag / R
    End Function

    Public Function CRDiv(ByVal R As Double, ByRef z As ComplexNumber) As ComplexNumber
        Dim Ratio As Double
        Dim denom As Double
        If Math.Abs(z.imag) < Math.Abs(z.real) Then
            Ratio = z.imag / z.real
            denom = z.real + z.imag * Ratio
            CRDiv.real = R / denom
            CRDiv.imag = -(R * Ratio / denom)
        Else
            Ratio = z.real / z.imag
            denom = z.imag + z.real * Ratio
            CRDiv.real = R * Ratio / denom
            CRDiv.imag = -(R / denom)
        End If
    End Function

    Public Function CExp(ByRef z As ComplexNumber) As ComplexNumber
        Dim reExp As Double

        If z.imag = 0 Then
            CExp.real = Math.Exp(z.real)
            CExp.imag = 0.0#
        Else
            If z.real = 0 Then
                CExp.real = Math.Cos(z.imag)
                CExp.imag = Math.Sin(z.imag)
            Else
                reExp = Math.Exp(z.real)
                CExp.real = reExp * Math.Cos(z.imag)
                CExp.imag = reExp * Math.Sin(z.imag)
            End If
        End If

    End Function



    Public Function CSquare(ByRef z As ComplexNumber) As ComplexNumber
        CSquare = CMult(z, z)
    End Function



    Public Function CInv(ByRef z As ComplexNumber) As ComplexNumber
        If z.imag = 0 Then
            CInv.real = 1.0# / z.real
            CInv.imag = 0.0#
        Else
            CInv = CRDiv(1.0#, z)
        End If
    End Function


    Public Function CAbs(ByRef z As ComplexNumber) As Double
        ' Absolute value of complex number |z|
        ' a.k.a. modulus or magnitude of complex number

        CAbs = Math.Sqrt(z.real ^ 2 + z.imag ^ 2)

    End Function

    Public Function PolyRoots(A0 As Double, A1 As Double, A2 As Double, A3 As Double, A4 As Double, ByRef p0 As ComplexNumber, ByRef p1 As ComplexNumber, ByRef p2 As ComplexNumber, ByRef p3 As ComplexNumber) As Integer
        Dim EPSILON As Double, Q As Double, R As Double, s As Double, T As Double, D As Double, R0 As Double
        Dim b1 As ComplexNumber, b2 As ComplexNumber, C1 As ComplexNumber, C2 As ComplexNumber, Dcmplx As ComplexNumber, SwapRoots As Boolean
        EPSILON = 1.0E-30

        '   initializeroots

        p0.real = 0
        p0.imag = 0
        p1.real = 0
        p1.imag = 0
        p2.real = 0
        p2.imag = 0
        p3.real = 0
        p3.imag = 0

        '   Divide out x if a0 is 0.  Do multiple times since a1 or a2 or a3 or a4 could also be 0
        If Math.Abs(A0) < EPSILON Then
            '   a0 first time
            A0 = A1
            A1 = A2
            A2 = A3
            A3 = A4
            A4 = 0
            If Math.Abs(A0) < EPSILON Then
                '   a1=a0 second time
                A0 = A1
                A1 = A2
                A2 = A3
                A3 = A4
                A4 = 0
                If Math.Abs(A0) < EPSILON Then
                    'a2=a0 third time
                    A0 = A1
                    A1 = A2
                    A2 = A3
                    A3 = A4
                    A4 = 0
                    If Math.Abs(A0) < EPSILON Then
                        'a3=a0 fourth time
                        A0 = A1
                        A1 = A2
                        A2 = A3
                        A3 = A4
                        A4 = 0
                        If Math.Abs(A0) < EPSILON Then
                            'a4=a0 fifth time time
                            A0 = 0
                            A1 = 0
                            A2 = 0
                            A3 = 0
                            A4 = 0
                        End If
                    End If
                End If
            End If
        End If

        '   Now Determine Order and solve
        If Math.Abs(A4) < EPSILON And Math.Abs(A3) < EPSILON And Math.Abs(A2) < EPSILON And Math.Abs(A1) < EPSILON Then
            '   Not a polynomial
            PolyRoots = 0
        ElseIf Math.Abs(A4) < EPSILON And Math.Abs(A3) < EPSILON And Math.Abs(A2) < EPSILON Then
            '   Linear Equation
            '   a1*x + a0 = 0

            PolyRoots = 1
            p0.real = -A0 / A1

        ElseIf Math.Abs(A4) < EPSILON And Math.Abs(A3) < EPSILON Then
            '   Quadratic Equation
            '   a2*x^2 + a1*x + a0 = 0
            PolyRoots = 2

            D = A1 * A1 - 4 * A2 * A0
            If Math.Abs(D) < EPSILON Then
                p0.real = -A1 / (2 * A2)
                p1.real = -A1 / (2 * A2)
            ElseIf D > 0 Then
                p0.real = (-A1 + Math.Sqrt(D)) / (2 * A2)
                p1.real = (-A1 - Math.Sqrt(D)) / (2 * A2)
            Else
                p0.real = -A1 / (2 * A2)
                p0.imag = Math.Sqrt(-D) / (2 * A2)

                p1.real = -A1 / (2 * A2)
                p1.imag = -Math.Sqrt(-D) / (2 * A2)

            End If
        ElseIf Math.Abs(A4) < EPSILON Then
            '   Cubic Equation
            '   a3*x^3 + a2*x^2 + a1*x+a0 =0
            PolyRoots = 3

            A0 = A0 / A3
            A1 = A1 / A3
            A2 = A2 / A3
            A3 = 1

            Q = (3 * A1 - A2 ^ 2) / 9
            R = (9 * A2 * A1 - 27 * A0 - 2 * A2 ^ 3) / 54

            D = Q ^ 3 + R ^ 2

            If D < 0 Then
                R0 = Math.Acos(R / Math.Sqrt(-Q ^ 3))
                p0.real = 2 * Math.Sqrt(-Q) * Math.Cos(R0 / 3) - A2 / 3.0#
                p1.real = 2 * Math.Sqrt(-Q) * Math.Cos(R0 / 3 + 2 * Math.PI / 3) - A2 / 3
                p2.real = 2 * Math.Sqrt(-Q) * Math.Cos(R0 / 3 + 4 * Math.PI / 3) - A2 / 3.0#

                p0.imag = 0
                p1.imag = 0
                p2.imag = 0
            Else
                D = Math.Sqrt(D)

                If R + D > 0 Then
                    s = (R + D) ^ (1.0# / 3)
                Else
                    s = -(Math.Abs(R + D)) ^ (1.0# / 3)
                End If

                If R - D > 0 Then
                    T = (R - D) ^ (1.0# / 3)
                Else
                    T = -(Math.Abs(R - D)) ^ (1.0# / 3)
                End If

                p0.real = s + T - A2 / 3

                p1.real = -(s + T) / 2 - A2 / 3
                p1.imag = Math.Sqrt(3) * (s - T) / 2

                p2.real = -(s + T) / 2 - A2 / 3
                p2.imag = -Math.Sqrt(3) * (s - T) / 2
            End If

        Else
            '   Quartic Equation
            '   a4*x^4 + a3*x^3 + a2*x^2 + a1*x+a0 =0
            PolyRoots = 4

            A0 = A0 / A4
            A1 = A1 / A4
            A2 = A2 / A4
            A3 = A3 / A4
            A4 = 1

            Call PolyRoots(4 * A2 * A0 - A1 ^ 2 - A3 ^ 2 * A0, A3 * A1 - 4 * A0, -A2, 1, 0, p0, p1, p2, p3)

            '       Find a real root
            If Math.Abs(p0.imag) < EPSILON Then
                R0 = p0.real
            ElseIf Math.Abs(p1.imag) < EPSILON Then
                R0 = p1.real
            ElseIf Math.Abs(p2.imag) < EPSILON Then
                R0 = p2.real
            ElseIf Math.Abs(p3.imag) < EPSILON Then
                R0 = p3.real
            Else
                MsgBox("Error!  No real roots found for equation!")
            End If

            s = A3 ^ 2 - 4 * A2 + 4 * R0
            T = R0 ^ 2 - 4 * A0

            If s < 0 Then
                b1.real = A3 / 2
                b1.imag = Math.Sqrt(Math.Abs(s)) / 2

                b2.real = A3 / 2
                b2.imag = -Math.Sqrt(Math.Abs(s)) / 2
            Else
                b1.real = (A3 + Math.Sqrt(s)) / 2
                b1.imag = 0

                b2.real = (A3 - Math.Sqrt(s)) / 2
                b2.imag = 0
            End If

            If T < 0 Then
                C1.real = R0 / 2
                C1.imag = -Math.Sqrt(Math.Abs(T)) / 2

                C2.real = R0 / 2
                C2.imag = Math.Sqrt(Math.Abs(T)) / 2
            Else
                C1.real = (R0 - Math.Sqrt(T)) / 2
                C1.imag = 0

                C2.real = (R0 + Math.Sqrt(T)) / 2
                C2.imag = 0
            End If

            '   Calculate the complex Determinant
            '   D = sqrt(b^2-4*a*c)

            Dcmplx = CSqrt(CSub(CSquare(b1), CMultR(C1, 4)))
            Dcmplx.real = Dcmplx.real / 2
            Dcmplx.imag = Dcmplx.imag / 2

            p0 = CAdd(CMultR(b1, -0.5), Dcmplx)
            p1 = CSub(CMultR(b1, -0.5), Dcmplx)

            Dcmplx = CSqrt(CSub(CSquare(b2), CMultR(C2, 4)))

            Dcmplx = CSub(CSquare(b2), CMultR(C2, 4))
            Dcmplx = CSqrt(Dcmplx)
            Dcmplx.real = Dcmplx.real / 2
            Dcmplx.imag = Dcmplx.imag / 2

            p2 = CAdd(CMultR(b2, -0.5), Dcmplx)
            p3 = CSub(CMultR(b2, -0.5), Dcmplx)

            '   Make sure that the c1 and c2 are not swapped
            If Math.Abs(p0.real + p1.real + p2.real + p3.real + A0) > 0.01 * Math.Abs(A0) Then
                SwapRoots = True
            ElseIf Math.Abs(CReal(CMult(p0, CMult(p1, CMult(p2, p3)))) - A4) > 0.01 * Math.Abs(A4) Then
                SwapRoots = False
            End If

            If True = SwapRoots Then
                Dcmplx = CSqrt(CSub(CSquare(b2), CMultR(C1, 4)))
                Dcmplx.real = Dcmplx.real / 2
                Dcmplx.imag = Dcmplx.imag / 2

                p0 = CAdd(CMultR(b2, -0.5), Dcmplx)
                p1 = CSub(CMultR(b2, -0.5), Dcmplx)

                Dcmplx = CSqrt(CSub(CSquare(b2), CMultR(C2, 4)))

                Dcmplx = CSub(CSquare(b1), CMultR(C2, 4))
                Dcmplx = CSqrt(Dcmplx)
                Dcmplx.real = Dcmplx.real / 2
                Dcmplx.imag = Dcmplx.imag / 2

                p2 = CAdd(CMultR(b1, -0.5), Dcmplx)
                p3 = CSub(CMultR(b1, -0.5), Dcmplx)
            End If

        End If

    End Function


End Module