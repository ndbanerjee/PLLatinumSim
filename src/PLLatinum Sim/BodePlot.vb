' PLLatinum Sim - PLL Simulation and Design Tool
' Copyright © 2025 Texas Instruments Incorporated - https://www.ti.com/
' SPDX-License-Identifier: MPL-2.0
' 
' This Source Code Form is subject to the terms of the Mozilla Public
' License, v. 2.0. If a copy of the MPL was not distributed with this
' file, You can obtain one at https://mozilla.org/MPL/2.0/.

Module CalculateBodePlot

    Public Sub UpdateBodePlotTab(ByRef frm As TIPLLatinumForm, BodeSheet As Object)

        Dim NumPoints As Long, lngValue As Long, dblValue As Double
        Dim Offset(10) As Double
        Dim Filter As LoopFilter
        Dim OpenLoopPhaseCorrection As Double, LastOpenLoopPhase As Double
        Dim Fmin As Double, Fmax As Double
        Dim i As Long, Ratio As Double, x As Double, j As Double, excelValue As Double, Value As Double
        Dim A0 As Double, A1 As Double, A2 As Double, A3 As Double, A4 As Double
        Dim p0 As ComplexNumber, p1 As ComplexNumber, p2 As ComplexNumber, p3 As ComplexNumber
        Dim saveFileDialog1 As New SaveFileDialog()
        Dim Ymin As Double, Ymax As Double

        'Get the number of points the user would like to plot from the textbox
        NumPoints = Convert.ToInt64(frm.txtbox_BD_Points.Text)

        'Get Fmin and Fmax numbers from textbox
        Fmin = Convert.ToDouble(frm.txtbox_BD_Xmin.Text) * 1000000
        Fmax = Convert.ToDouble(frm.txtbox_BD_Xmax.Text) * 1000000

        frm.chart_BD_Primary.ChartAreas(0).AxisX.LabelStyle.Format = "0e0"

        'Get user defined Offset numbers from textbox
        Offset(1) = Convert.ToDouble(frm.txtbox_BD_Offset1.Text) * 1000
        Offset(2) = Convert.ToDouble(frm.txtbox_BD_Offset2.Text) * 1000
        Offset(3) = Convert.ToDouble(frm.txtbox_BD_Offset3.Text) * 1000
        Offset(4) = Convert.ToDouble(frm.txtbox_BD_Offset4.Text) * 1000
        Offset(5) = Convert.ToDouble(frm.txtbox_BD_Offset5.Text) * 1000

        'Call GetFilterValues to get filter parameters, pass the Form to retrieve numbers from the textbox
        Filter = GetFilterValues(frm)



        Call CalculateFilterCharacteristics(Filter)

        '   Fix Up potential GUI Errors
        lngValue = CLng(frm.txtbox_BD_Points.Text)
        If lngValue < 1 Then frm.txtbox_BD_Points.Text = "1"

        dblValue = CDbl(frm.txtbox_BD_Xmin.Text)
        If dblValue < 0.00001 Then
            frm.txtbox_BD_Xmin.Text = 0.00001
            dblValue = 0.00001
        End If

        dblValue = CDbl(frm.txtbox_BD_Xmax.Text)
        If dblValue < dblValue Then
            frm.txtbox_BD_Xmax.Text = dblValue
        End If

        dblValue = CDbl(frm.txtbox_BD_Ymin.Text)
        dblValue = CDbl(frm.txtbox_BD_Ymax.Text)
        If dblValue < dblValue Then
            frm.txtbox_BD_Ymax.Text = dblValue + 1
        End If


        dblValue = CDbl(frm.txtbox_BD_Offset1.Text)
        If dblValue < 0 Then frm.txtbox_BD_Offset1.Text = 0

        dblValue = CDbl(frm.txtbox_BD_Offset2.Text)
        If dblValue < 0 Then frm.txtbox_BD_Offset2.Text = 0

        dblValue = CDbl(frm.txtbox_BD_Offset3.Text)
        If dblValue < 0 Then frm.txtbox_BD_Offset3.Text = 0

        dblValue = CDbl(frm.txtbox_BD_Offset4.Text)
        If dblValue < 0 Then frm.txtbox_BD_Offset4.Text = 0

        dblValue = CDbl(frm.txtbox_BD_Offset5.Text)
        If dblValue < 0 Then frm.txtbox_BD_Offset5.Text = 0



        'Format the calculated values from the Filter and place them inside their respective textboxes on the Form.
        'The .ToString method formats the number to 4 decimal places.

        frm.txtbox_FD_BW_Actual.Text = Filter.BW / (2000 * Math.PI)
        frm.txtbox_FD_PM_Actual.Text = Filter.Phi.ToString("#.####")
        frm.txtbox_FD_GA_Actual.Text = Filter.Gamma.ToString("#.####")
        frm.txtbox_FD_T31_Actual.Text = (Filter.T31 * 100).ToString("#.####")
        frm.txtbox_FD_T43_Actual.Text = (Filter.T43 * 100).ToString("#.####")

        If ("Passive" = Filter.Type) Or ("Active Type A" = Filter.Type) Or ("Active Type B" = Filter.Type) Or ("Active Type C" = Filter.Type) Or ("Ideal NonComponent" = Filter.Type) Then
            frm.txtbox_BD_BW.Text = Filter.BW / (2000 * Math.PI)
            frm.txtbox_BD_PM.Text = Filter.Phi.ToString("#.####")
            frm.txtbox_BD_GA.Text = Filter.Gamma.ToString("#.####")
            frm.txtbox_BD_T31.Text = (Filter.T31 * 100).ToString("#.####")
            frm.txtbox_BD_T43.Text = (Filter.T43 * 100).ToString("#.####")
            frm.txtbox_BD_GM.Text = Math.Round(Filter.GainMargin, 1)

            x = 0.5 * Math.Sqrt(Math.Sin(Filter.Phi * Math.PI / 180) / (1 - Math.Cos(Filter.Phi * Math.PI / 180)))

            x = 0.5 * Math.Sqrt(Math.Cos(Filter.Phi * Math.PI / 180) / (1 - Math.Sin(Filter.Phi * Math.PI / 180)))

            frm.txtBox_BD_DampingFactor.Text = x
            frm.txtbox_BD_NaturalFrequency.Text = Filter.BW / (2000 * Math.PI * 2 * x)
        Else
            If ("Infinite Bandwidth" = Filter.Type) Then
                frm.txtbox_BD_BW.Text = "Infinite"
            ElseIf ("0 Hz Bandwidth" = Filter.Type) Then
                frm.txtbox_BD_BW.Text = "0"
            Else
                frm.txtbox_BD_BW.Text = Filter.BW / (2000 * Math.PI)
            End If
            frm.txtbox_BD_PM.Text = "n/a"
            frm.txtbox_BD_GA.Text = "n/a"
            frm.txtbox_BD_T31.Text = "n/a"
            frm.txtbox_BD_T43.Text = "n/a"
            frm.txtbox_BD_GM.Text = "n/a"
            frm.txtBox_BD_DampingFactor.Text = "n/a"
            frm.txtbox_BD_NaturalFrequency.Text = "n/a"

        End If




        frm.txtbox_BD_A0.Text = Filter.A0.ToString("0.####e0")
        frm.txtbox_BD_T2.Text = Filter.T2.ToString("0.####e0")
        frm.txtbox_BD_T2_Frequency.Text = (1 / Filter.T2 / (2000 * Math.PI)).ToString("0.####e0")

        If Filter.Order > 1 Then
            frm.txtbox_BD_T1.Text = Filter.T1.ToString("0.####e0")
            frm.txtbox_BD_T1_Frequency.Text = (1 / Filter.T1 / (2000 * Math.PI)).ToString("0.####e0")
            frm.txtbox_BD_A1.Text = Filter.A1.ToString("0.####e0")
        Else
            frm.txtbox_BD_T1.Text = 0
            frm.txtbox_BD_T1_Frequency.Text = "n/a"
            frm.txtbox_BD_A1.Text = 0

        End If

        If Filter.Order > 2 Then
            frm.txtbox_BD_T3.Text = Filter.T3.ToString("0.####e0")
            frm.txtbox_BD_T3_Frequency.Text = (1 / Filter.T3 / (2000 * Math.PI)).ToString("0.####e0")
            frm.txtbox_BD_A2.Text = Filter.A2.ToString("0.####e0")
        Else
            frm.txtbox_BD_T3.Text = 0
            frm.txtbox_BD_T3_Frequency.Text = "n/a"
            frm.txtbox_BD_A2.Text = 0
        End If

        If Filter.Order > 3 Then
            frm.txtbox_BD_T4.Text = Filter.T4.ToString("0.####e0")
            frm.txtbox_BD_T4_Frequency.Text = (1 / Filter.T4 / (2000 * Math.PI)).ToString("0.####e0")
            frm.txtbox_BD_A3.Text = Filter.A3.ToString("0.####e0")
        Else
            frm.txtbox_BD_T4.Text = 0
            frm.txtbox_BD_T4_Frequency.Text = "n/a"
            frm.txtbox_BD_A3.Text = 0
        End If

        'Now Calculate the Closed Loop Poles from Filter Coefficients
        If (Filter.Type = "Infinite Bandwidth") Or (Filter.Type = "0 Hz Bandwidth") Or (Filter.Type = "Brick Wall") Or (Filter.Type = "Ideal NonComponent") Then

            frm.txtbox_BD_T2.Text = "n/a"
            frm.txtbox_BD_T2_Frequency.Text = "n/a"

            frm.txtbox_BD_T1.Text = "n/a"
            frm.txtbox_BD_T1_Frequency.Text = "n/a"

            frm.txtbox_BD_T3.Text = "n/a"
            frm.txtbox_BD_T3_Frequency.Text = "n/a"

            frm.txtbox_BD_T4.Text = "n/a"
            frm.txtbox_BD_T4_Frequency.Text = "n/a"

            frm.txtbox_BD_p0_real.Text = "n/a"
            frm.txtbox_BD_p0_imag.Text = "n/a"
            frm.txtbox_BD_p0_freq.Text = "n/a"

            frm.txtbox_BD_p1_real.Text = "n/a"
            frm.txtbox_BD_p1_imag.Text = "n/a"
            frm.txtbox_BD_p1_freq.Text = "n/a"

            frm.txtbox_BD_p2_real.Text = "n/a"
            frm.txtbox_BD_p2_imag.Text = "n/a"
            frm.txtbox_BD_p2_freq.Text = "n/a"

            frm.txtbox_BD_p3_real.Text = "n/a"
            frm.txtbox_BD_p3_imag.Text = "n/a"
            frm.txtbox_BD_p3_freq.Text = "n/a"

            '   *** End Modifications
            'The .ToString method formats the number to 4 decimal places.
        ElseIf Filter.Order = 1 Then
            A4 = 0
            A3 = 0
            A2 = 1
            A0 = (Filter.Fpd * Filter.Kpd / (Filter.N * Filter.A0)).ToString("0.####e0")
            A1 = (Filter.T2 * Filter.Kpd / (Filter.N * Filter.A0)).ToString("0.####e0")

            Call PolyRoots(A0, A1, A2, A3, A4, p0, p1, p2, p3)

            frm.txtbox_BD_p0_real.Text = p0.real.ToString("0.####e0")
            frm.txtbox_BD_p0_imag.Text = p0.imag.ToString("0.####e0")
            frm.txtbox_BD_p0_freq.Text = (1 / CAbs(p0) / (2000 * Math.PI)).ToString("0.####e0")

            frm.txtbox_BD_p1_real.Text = p1.real.ToString("0.####e0")
            frm.txtbox_BD_p1_imag.Text = p1.imag.ToString("0.####e0")
            frm.txtbox_BD_p1_freq.Text = (1 / CAbs(p1) / (2000 * Math.PI)).ToString("0.####e0")

            frm.txtbox_BD_p2_real.Text = 0
            frm.txtbox_BD_p2_imag.Text = 0
            frm.txtbox_BD_p2_freq.Text = "n/a"

            frm.txtbox_BD_p3_real.Text = 0
            frm.txtbox_BD_p3_imag.Text = 0
            frm.txtbox_BD_p3_freq.Text = "n/a"

        ElseIf Filter.Order = 2 Then
            A4 = 0
            A3 = 1
            A2 = (Filter.A0 / Filter.A1).ToString("0.####e0")
            A0 = (Filter.Kvco * Filter.Kpd / (Filter.N * Filter.A1)).ToString("0.####e0")
            A1 = (Filter.T2 * Filter.Kvco * Filter.Fpd * Filter.Kpd / (Filter.N * Filter.A1)).ToString("0.####e0")

            Call PolyRoots(A0, A1, A2, A3, A4, p0, p1, p2, p3)

            frm.txtbox_BD_p0_real.Text = p0.real.ToString("0.####e0")
            frm.txtbox_BD_p0_imag.Text = p0.imag.ToString("0.####e0")
            frm.txtbox_BD_p0_freq.Text = (1 / CAbs(p0) / (2000 * Math.PI)).ToString("0.####e0")

            frm.txtbox_BD_p1_real.Text = p1.real.ToString("0.####e0")
            frm.txtbox_BD_p1_imag.Text = p1.imag.ToString("0.####e0")
            frm.txtbox_BD_p1_freq.Text = (1 / CAbs(p1) / (2000 * Math.PI)).ToString("0.####e0")

            frm.txtbox_BD_p2_real.Text = p2.real.ToString("0.####e0")
            frm.txtbox_BD_p2_imag.Text = p2.imag.ToString("0.####e0")
            frm.txtbox_BD_p2_freq.Text = (1 / CAbs(p2) / (2000 * Math.PI)).ToString("0.####e0")

            frm.txtbox_BD_p3_real.Text = 0
            frm.txtbox_BD_p3_imag.Text = 0
            frm.txtbox_BD_p3_freq.Text = "n/a"

        ElseIf Filter.Order > 2 Then
            '   For 3rd Order, these equations are exact.  For 4th Order, throw away highest order coefficient (a5) and approximate as a 3rd order.
            A4 = 1
            A3 = (Filter.A1 / Filter.A2).ToString("0.####e0")
            A2 = (Filter.A0 / Filter.A2).ToString("0.####e0")
            A1 = (Filter.T2 * Filter.Kvco * Filter.Kpd / (Filter.N * Filter.A2)).ToString("0.####e0")
            A0 = (Filter.Kvco * Filter.Kpd / (Filter.N * Filter.A2)).ToString("0.####e0")

            Call PolyRoots(A0, A1, A2, A3, A4, p0, p1, p2, p3)

            frm.txtbox_BD_p0_real.Text = p0.real.ToString("0.####e0")
            frm.txtbox_BD_p0_imag.Text = p0.imag.ToString("0.####e0")
            frm.txtbox_BD_p0_freq.Text = (1 / CAbs(p0) / (2000 * Math.PI)).ToString("0.####e0")

            frm.txtbox_BD_p1_real.Text = p1.real.ToString("0.####e0")
            frm.txtbox_BD_p1_imag.Text = p1.imag.ToString("0.####e0")
            frm.txtbox_BD_p1_freq.Text = (1 / CAbs(p1) / (2000 * Math.PI)).ToString("0.####e0")

            frm.txtbox_BD_p2_real.Text = p2.real.ToString("0.####e0")
            frm.txtbox_BD_p2_imag.Text = p2.imag.ToString("0.####e0")
            frm.txtbox_BD_p2_freq.Text = (1 / CAbs(p2) / (2000 * Math.PI)).ToString("0.####e0")

            frm.txtbox_BD_p3_real.Text = p3.real.ToString("0.####e0")
            frm.txtbox_BD_p3_imag.Text = p3.imag.ToString("0.####e0")
            frm.txtbox_BD_p3_freq.Text = (1 / CAbs(p3) / (2000 * Math.PI)).ToString("0.####e0")
        End If

        'Clear out the graph in case there are previous values
        frm.chart_BD_Primary.Series("VCO Gain").Points.Clear()
        frm.chart_BD_Primary.Series("Closed Loop Gain").Points.Clear()
        frm.chart_BD_Primary.Series("Open Loop Gain").Points.Clear()
        frm.chart_BD_Primary.Series("Phase Margin").Points.Clear()

        frm.chart_BD_Primary.Series("VCO Gain").IsVisibleInLegend = True
        frm.chart_BD_Primary.Series("Closed Loop Gain").IsVisibleInLegend = True
        frm.chart_BD_Primary.Series("Open Loop Gain").IsVisibleInLegend = True
        frm.chart_BD_Primary.Series("Phase Margin").IsVisibleInLegend = True


        frm.lbl_BD_Markers_VCOGain.Show()
        frm.txtbox_BD_VCOGain1.Show()
        frm.txtbox_BD_VCOGain2.Show()
        frm.txtbox_BD_VCOGain3.Show()
        frm.txtbox_BD_VCOGain4.Show()
        frm.txtbox_BD_VCOGain5.Show()

        frm.lbl_BD_Markers_OpenLoop.Show()
        frm.txtbox_BD_OpenLoop1.Show()
        frm.txtbox_BD_OpenLoop2.Show()
        frm.txtbox_BD_OpenLoop3.Show()
        frm.txtbox_BD_OpenLoop4.Show()
        frm.txtbox_BD_OpenLoop5.Show()

        frm.lbl_BD_Markers_ClosedLoop.Show()
        frm.txtbox_BD_ClosedLoop1.Show()
        frm.txtbox_BD_ClosedLoop2.Show()
        frm.txtbox_BD_ClosedLoop3.Show()
        frm.txtbox_BD_ClosedLoop4.Show()
        frm.txtbox_BD_ClosedLoop5.Show()


        frm.chart_BD_Primary.ChartAreas(0).AxisX.Minimum = Fmin
        frm.chart_BD_Primary.ChartAreas(0).AxisX.Maximum = Fmax
        Ratio = (Fmax / Fmin) ^ (1 / (NumPoints - 1))
        x = Fmin / Ratio * 2 * Math.PI

        'Create an Array with NumPoints of Rows and 5 columns.
        Dim BodePlotArray(NumPoints, 5)


        'In this loop I save the (x,y) values into the BodePlotArray. Each Column in the BodePlotArray is for Series Data
        LastOpenLoopPhase = 0
        OpenLoopPhaseCorrection = 0
        Ymin = 1000000000000.0
        Ymax = -1000000000000.0

        For i = 1 To NumPoints
            x = x * Ratio
            j = x / (2 * Math.PI)
            BodePlotArray(i - 1, 0) = j         'j is the Offset and save it into Column 0

            '   VCO Gain
            excelValue = 2.0# * Convert2dB(VCOGain(x, Filter))       'excelValue saves the value of Y point  
            frm.chart_BD_Primary.Series("VCO Gain").Points.AddXY(j, excelValue)   'Plot the (x,y) value on the graph for VCO Gain
            BodePlotArray(i - 1, 1) = excelValue 'Save the (x,y) value in BodePlotArray
            If excelValue > Ymax Then
                Ymax = excelValue
            End If
            If excelValue < Ymin Then
                Ymin = excelValue
            End If

            '   Closed Loop Gain
            excelValue = 2.0# * Convert2dB(ClosedLoopGain(x, Filter))    'excelValue saves the value of Y point  
            frm.chart_BD_Primary.Series("Closed Loop Gain").Points.AddXY(j, excelValue)   'Plot the (x,y) value on the graph for Closed Loop Gain
            BodePlotArray(i - 1, 2) = excelValue    'Save the (x,y) value in BodePlotArray
            If excelValue > Ymax Then
                Ymax = excelValue
            End If
            If excelValue < Ymin Then
                Ymin = excelValue
            End If

            '   Open Loop Gain
            excelValue = (2.0# * Convert2dB(OpenLoopGain(x, Filter)))     'excelValue saves the value of Y point 
            frm.chart_BD_Primary.Series("Open Loop Gain").Points.AddXY(j, excelValue)     'Plot the (x,y) value on the graph for Open Loop Gain
            BodePlotArray(i - 1, 3) = excelValue    'Save the (x,y) value in BodePlotArray
            If excelValue > Ymax Then
                Ymax = excelValue
            End If
            If excelValue < Ymin Then
                Ymin = excelValue
            End If

            '   Open Loop Phase
            excelValue = OpenLoopPhase(x, Filter) + OpenLoopPhaseCorrection   'excelValue saves the value of Y point 
            If excelValue > 140 + LastOpenLoopPhase Then
                OpenLoopPhaseCorrection = OpenLoopPhaseCorrection - 180 '   This corrects for the 180 degree phase shift in the plot
                excelValue = excelValue - 180
            End If
            If excelValue > Ymax Then
                Ymax = excelValue
            End If
            If excelValue < Ymin Then
                Ymin = excelValue
            End If

            frm.chart_BD_Primary.Series("Phase Margin").Points.AddXY(j, excelValue)    'Plot the (x,y) value on the graph for Open Loop Phase
            BodePlotArray(i - 1, 4) = excelValue     'Save the (x,y) value in BodePlotArray

            LastOpenLoopPhase = excelValue

            '   Rolloff
            BodePlotArray(i - 1, 5) = BodePlotArray(i - 1, 2) - 20 * Math.Log10(Filter.N)
        Next i

        '   Remove Inappropriate Series
        If ("0 Hz Bandwidth" = Filter.Type) Or ("Infinite Bandwidth" = Filter.Type) Or ("Brick Wall" = Filter.Type) Or ("Ideal NonComponent" = Filter.Type) Then
            frm.chart_BD_Primary.Series("Open Loop Gain").IsVisibleInLegend = False
            frm.chart_BD_Primary.Series("Open Loop Gain").Points.Clear()

            frm.lbl_BD_Markers_OpenLoop.Hide()
            frm.txtbox_BD_OpenLoop1.Hide()
            frm.txtbox_BD_OpenLoop2.Hide()
            frm.txtbox_BD_OpenLoop3.Hide()
            frm.txtbox_BD_OpenLoop4.Hide()
            frm.txtbox_BD_OpenLoop5.Hide()

            frm.chart_BD_Primary.Series("Phase Margin").IsVisibleInLegend = False
            frm.chart_BD_Primary.Series("Phase Margin").Points.Clear()
            If ("0 Hz Bandwidth" = Filter.Type) Then
                frm.chart_BD_Primary.Series("Closed Loop Gain").IsVisibleInLegend = False
                frm.chart_BD_Primary.Series("Closed Loop Gain").Points.Clear()

                frm.lbl_BD_Markers_ClosedLoop.Hide()
                frm.txtbox_BD_ClosedLoop1.Hide()
                frm.txtbox_BD_ClosedLoop2.Hide()
                frm.txtbox_BD_ClosedLoop3.Hide()
                frm.txtbox_BD_ClosedLoop4.Hide()
                frm.txtbox_BD_ClosedLoop5.Hide()
            ElseIf ("Infinite Bandwidth" = Filter.Type) Then
                frm.chart_BD_Primary.Series("VCO Gain").IsVisibleInLegend = False
                frm.chart_BD_Primary.Series("VCO Gain").Points.Clear()

                frm.lbl_BD_Markers_VCOGain.Hide()
                frm.txtbox_BD_VCOGain1.Hide()
                frm.txtbox_BD_VCOGain2.Hide()
                frm.txtbox_BD_VCOGain3.Hide()
                frm.txtbox_BD_VCOGain4.Hide()
                frm.txtbox_BD_VCOGain5.Hide()
            End If

        End If

        '   Scale Graph Y axis

        If frm.chkbox_BD_Autoscale.Checked Then
            Ymax = Ymax + 5
            If ("Brick Wall" = Filter.Type) Or ("Infinite Bandwidth" = Filter.Type) Then
                Ymax = 20 * Math.Ceiling(Ymax / 20)
                Ymin = -100
            ElseIf ("0 Hz Bandwidth" = Filter.Type) Then
                Ymax = 20
                Ymin = -120
            Else
                Ymin = 20 * Math.Floor(Ymin / 20)
                Ymax = 20 * Math.Ceiling(Ymax / 20)
            End If

            frm.chart_BD_Primary.ChartAreas(0).AxisY.Minimum = Ymin
            frm.chart_BD_Primary.ChartAreas(0).AxisY.Maximum = Ymax
        Else
            frm.chart_BD_Primary.ChartAreas(0).AxisY.Minimum = Convert.ToDouble(frm.txtbox_BD_Ymin.Text)
            frm.chart_BD_Primary.ChartAreas(0).AxisY.Maximum = Convert.ToDouble(frm.txtbox_BD_Ymax.Text)
        End If


        If frm.MenuItem_Data_ExportDataToExcel.Checked Then
            'Make the Labels for the top Row
            BodeSheet.Range("A1").Value = "Offset (kHz)"
            BodeSheet.Range("B1").Value = "VCO Gain"
            BodeSheet.Range("C1").Value = "Closed Loop Gain"
            BodeSheet.Range("D1").Value = "Open Loop Gain"
            BodeSheet.Range("E1").Value = "Phase Margin"
            BodeSheet.Range("F1").Value = "Rolloff"
            BodeSheet.Range("A1:F1").Font.Bold = True
            BodeSheet.Range("A1:F1").ColumnWidth = 16

            'Place the User Specified Offset in Excel
            BodeSheet.Cells(2, 1) = Offset(1) / 1000
            BodeSheet.Cells(3, 1) = Offset(2) / 1000
            BodeSheet.Cells(4, 1) = Offset(3) / 1000
            BodeSheet.Cells(5, 1) = Offset(4) / 1000
            BodeSheet.Cells(6, 1) = Offset(5) / 1000

            'Calculate the Y values are the specified Offset

            For i = 1 To 5
                BodeSheet.Cells(i + 1, 2) = 2 * Convert2dB(VCOGain(Offset(i) * 2 * Math.PI, Filter))
                BodeSheet.Cells(i + 1, 3) = 2 * Convert2dB(ClosedLoopGain(Offset(i) * 2 * Math.PI, Filter))
                BodeSheet.Cells(i + 1, 4) = 2 * Convert2dB(OpenLoopGain(Offset(i) * 2 * Math.PI, Filter))
                BodeSheet.Cells(i + 1, 5) = OpenLoopPhase(Offset(i) * 2 * Math.PI, Filter)
                BodeSheet.Cells(i + 1, 6) = BodeSheet.Cells(i + 1, 3).Value - 20 * Math.Log10(Filter.N)
            Next i
        End If

        Value = (2 * Convert2dB(VCOGain(Offset(1) * 2 * Math.PI, Filter)))
        frm.txtbox_BD_VCOGain1.Text = Math.Round(Value, 1)
        If frm.txtbox_BD_VCOGain1.Text = "" Then frm.txtbox_BD_VCOGain1.Text = "0"
        frm.txtbox_BD_ClosedLoop1.Text = (2 * Convert2dB(ClosedLoopGain(Offset(1) * 2 * Math.PI, Filter))).ToString("####.#")
        If frm.txtbox_BD_ClosedLoop1.Text = "" Then frm.txtbox_BD_ClosedLoop1.Text = "0"
        frm.txtbox_BD_OpenLoop1.Text = (2 * Convert2dB(OpenLoopGain(Offset(1) * 2 * Math.PI, Filter))).ToString("####.#")

        If ("Brick Wall" = Filter.Type) Then
            If (Value < -400) Then
                frm.txtbox_BD_VCOGain1.Text = "None"
            Else
                frm.txtbox_BD_ClosedLoop1.Text = "None"
            End If
        End If


        Value = (2 * Convert2dB(VCOGain(Offset(2) * 2 * Math.PI, Filter)))
        frm.txtbox_BD_VCOGain2.Text = Math.Round(Value, 1)
        frm.txtbox_BD_ClosedLoop2.Text = (2 * Convert2dB(ClosedLoopGain(Offset(2) * 2 * Math.PI, Filter))).ToString("####.#")
        frm.txtbox_BD_OpenLoop2.Text = (2 * Convert2dB(OpenLoopGain(Offset(2) * 2 * Math.PI, Filter))).ToString("####.#")

        If ("Brick Wall" = Filter.Type) Then
            If (Value < -400) Then
                frm.txtbox_BD_VCOGain2.Text = "None"
            Else
                frm.txtbox_BD_ClosedLoop2.Text = "None"
            End If
        End If


        Value = (2 * Convert2dB(VCOGain(Offset(3) * 2 * Math.PI, Filter)))
        frm.txtbox_BD_VCOGain3.Text = Math.Round(Value, 1)
        frm.txtbox_BD_ClosedLoop3.Text = (2 * Convert2dB(ClosedLoopGain(Offset(3) * 2 * Math.PI, Filter))).ToString("####.#")
        frm.txtbox_BD_OpenLoop3.Text = (2 * Convert2dB(OpenLoopGain(Offset(3) * 2 * Math.PI, Filter))).ToString("####.#")

        If ("Brick Wall" = Filter.Type) Then
            If (Value < -400) Then
                frm.txtbox_BD_VCOGain3.Text = "None"
            Else
                frm.txtbox_BD_ClosedLoop3.Text = "None"
            End If
        End If


        Value = (2 * Convert2dB(VCOGain(Offset(4) * 2 * Math.PI, Filter)))
        frm.txtbox_BD_VCOGain4.Text = Math.Round(Value, 1)
        frm.txtbox_BD_ClosedLoop4.Text = (2 * Convert2dB(ClosedLoopGain(Offset(4) * 2 * Math.PI, Filter))).ToString("####.#")
        frm.txtbox_BD_OpenLoop4.Text = (2 * Convert2dB(OpenLoopGain(Offset(4) * 2 * Math.PI, Filter))).ToString("####.#")

        If ("Brick Wall" = Filter.Type) Then
            If (Value < -400) Then
                frm.txtbox_BD_VCOGain4.Text = "None"
            Else
                frm.txtbox_BD_ClosedLoop4.Text = "None"
            End If
        End If


        Value = (2 * Convert2dB(VCOGain(Offset(5) * 2 * Math.PI, Filter)))
        frm.txtbox_BD_VCOGain5.Text = Math.Round(Value, 1)
        frm.txtbox_BD_ClosedLoop5.Text = (2 * Convert2dB(ClosedLoopGain(Offset(5) * 2 * Math.PI, Filter))).ToString("####.#")
        frm.txtbox_BD_OpenLoop5.Text = (2 * Convert2dB(OpenLoopGain(Offset(5) * 2 * Math.PI, Filter))).ToString("####.#")

        If ("Brick Wall" = Filter.Type) Then
            If (Value < -400) Then
                frm.txtbox_BD_VCOGain5.Text = "None"
            Else
                frm.txtbox_BD_ClosedLoop5.Text = "None"
            End If
        End If

        If frm.MenuItem_Data_ExportDataToExcel.Checked Then
            BodeSheet.Range("A10").Value = "Offset (Hz)"
            BodeSheet.Range("B10").Value = "VCO Gain"
            BodeSheet.Range("C10").Value = "Closed Loop Gain"
            BodeSheet.Range("D10").Value = "Open Loop Gain"
            BodeSheet.Range("E10").Value = "Phase Margin"
            BodeSheet.Range("F10").Value = "Rolloff"
            BodeSheet.Range("A10:F10").Font.Bold = True
            BodeSheet.Range("A10:F10").ColumnWidth = 16

            BodeSheet.Range("A11").Resize(NumPoints, 6).Value = BodePlotArray
        End If


    End Sub

End Module