' PLLatinum Sim - PLL Simulation and Design Tool
' Copyright © 2025 Texas Instruments Incorporated - https://www.ti.com/
' SPDX-License-Identifier: MPL-2.0
' 
' This Source Code Form is subject to the terms of the Mozilla Public
' License, v. 2.0. If a copy of the MPL was not distributed with this
' file, You can obtain one at https://mozilla.org/MPL/2.0/.

Module DesignFilter

    Public Function DesignFilterInputs(ByRef frm As TIPLLatinumForm) As Boolean
        Dim Filter As LoopFilter
        Dim TestFilter As LoopFilter

        Dim i As Integer, ErrorFlag As Integer, SmallestError As Double, ClosestMatch As Double, Mismatch As Double

        'Get the Filter Characteristics from the User Inputs
        Filter = GetFilterValues(frm)

        frm.UpdateFilterForRestrictedComponents(Filter)

        frm.txtbox_FD_MinHighOrderCap.BackColor = SystemColors.Window
        frm.txtbox_FD_BW.BackColor = SystemColors.Window

        'Copy Filter into TestFilter. TestFilter is used to do the calculations for the filter.
        TestFilter = Filter

        'Depending on the Filter Order, TestFilter will be passed through to the correct function.
        If Filter.Order = 2 Then
            ErrorFlag = DesignFilter_2ndOrder(TestFilter)
        ElseIf Filter.Order = 3 Then
            ErrorFlag = DesignFilter_3rdOrder(TestFilter)
        ElseIf Filter.Order = 4 Then
            ErrorFlag = DesignFilter_4thOrder(TestFilter)
        End If

        '   Show Design Warnings
        frm.ListBox_FD_DesignWarnings.Items.Clear()
        DesignFilterInputs = True

        If Double.IsNaN(TestFilter.C1) Or Double.IsNaN(TestFilter.C2) Or Double.IsNaN(TestFilter.C3) Or Double.IsNaN(TestFilter.C4) Or Double.IsNaN(TestFilter.R1) Or Double.IsNaN(TestFilter.R2) Or Double.IsNaN(TestFilter.R3) Or Double.IsNaN(TestFilter.R4) Then
            frm.ListBox_FD_DesignWarnings.Items.Add("Components Not a Number -- Reverting to Original Values ")
            DesignFilterInputs = False
        End If

        'Set the error code it there is any
        If (ErrorFlag Mod 2) = 1 Then
            ErrorFlag = ErrorFlag - 1
            frm.ListBox_FD_DesignWarnings.Items.Add("Design Failure")
            DesignFilterInputs = False
        End If

        ErrorFlag = ErrorFlag / 2

        If (ErrorFlag Mod 2) = 1 Then
            ErrorFlag = ErrorFlag - 1
            frm.ListBox_FD_DesignWarnings.Items.Add("Design Not Supported")
        End If
        ErrorFlag = ErrorFlag / 2


        If (ErrorFlag Mod 2) = 1 Then
            ErrorFlag = ErrorFlag - 1
            frm.ListBox_FD_DesignWarnings.Items.Add("Forced Components Restrict BW")
        End If
        ErrorFlag = ErrorFlag / 2

        If (ErrorFlag Mod 2) = 1 Then
            ErrorFlag = ErrorFlag - 1
            frm.ListBox_FD_DesignWarnings.Items.Add("Forced Components Restrict Phi")
        End If
        ErrorFlag = ErrorFlag / 2

        If (ErrorFlag Mod 2) = 1 Then
            ErrorFlag = ErrorFlag - 1
            frm.ListBox_FD_DesignWarnings.Items.Add("Forced Components Restrict Gamma")
        End If
        ErrorFlag = ErrorFlag / 2

        If (ErrorFlag Mod 2) = 1 Then
            ErrorFlag = ErrorFlag - 1
            frm.ListBox_FD_DesignWarnings.Items.Add("Forced Components Restrict T3/T1")
        End If
        ErrorFlag = ErrorFlag / 2

        If (ErrorFlag Mod 2) = 1 Then
            ErrorFlag = ErrorFlag - 1
            frm.ListBox_FD_DesignWarnings.Items.Add("Forced Components Restrict T4/T3 ")
        End If
        ErrorFlag = ErrorFlag / 2

        If (ErrorFlag Mod 2) = 1 Then
            ErrorFlag = ErrorFlag - 1
            frm.ListBox_FD_DesignWarnings.Items.Add("VCOCap/MinHighCap Restrict BW")
            If ("0" <> frm.txtbox_FD_MinHighOrderCap.Text) Then
                frm.txtbox_FD_MinHighOrderCap.BackColor = Color.Yellow
            End If
            frm.txtbox_FD_BW.BackColor = Color.Yellow
        End If

        ErrorFlag = ErrorFlag / 2

        If (ErrorFlag Mod 2) = 1 Then
            ErrorFlag = ErrorFlag - 1
            frm.ListBox_FD_DesignWarnings.Items.Add("Minimum High Order Capacitance Ignored")
        End If


        If frm.ListBox_FD_DesignWarnings.Items.Count = 0 Then
            frm.grpbox_FD_DesignWarnings.Hide()
        Else
            frm.grpbox_FD_DesignWarnings.Show()
        End If

        '   Pick from Listed Components if Rounding option is chosen
        If (1 = Filter.C1_Restrict) Then
            SmallestError = 1.0E+15
            ClosestMatch = -1
            For i = 0 To frm.cmb_FD_C1.Items.Count - 1
                Mismatch = CDbl(frm.cmb_FD_C1.Items(i)) * 0.000000001 - TestFilter.C1
                If (Mismatch < 0) Then Mismatch = -Mismatch

                If (Mismatch < SmallestError) Then
                    SmallestError = Mismatch
                    ClosestMatch = CDbl(frm.cmb_FD_C1.Items(i)) * 0.000000001
                End If
            Next
            If (ClosestMatch > -0.5) Then TestFilter.C1 = ClosestMatch
            frm.cmb_FD_C1.Text = CStr(1000000000.0 * TestFilter.C1)
        End If

        If (1 = Filter.C2_Restrict) Then
            SmallestError = 1.0E+15
            ClosestMatch = -1
            For i = 0 To frm.cmb_FD_C2.Items.Count - 1
                Mismatch = CDbl(frm.cmb_FD_C2.Items(i)) * 0.000000001 - TestFilter.C2
                If (Mismatch < 0) Then Mismatch = -Mismatch

                If (Mismatch < SmallestError) Then
                    SmallestError = Mismatch
                    ClosestMatch = CDbl(frm.cmb_FD_C2.Items(i)) * 0.000000001
                End If
            Next
            If (ClosestMatch > -0.5) Then TestFilter.C2 = ClosestMatch
            frm.cmb_FD_C2.Text = CStr(1000000000.0 * TestFilter.C2)
        End If


        If (1 = Filter.C3_Restrict) Then
            SmallestError = 1.0E+15
            ClosestMatch = -1
            For i = 0 To frm.cmb_FD_C3.Items.Count - 1
                Mismatch = CDbl(frm.cmb_FD_C3.Items(i)) * 0.000000001 - TestFilter.C3
                If (Mismatch < 0) Then Mismatch = -Mismatch

                If (Mismatch < SmallestError) Then
                    SmallestError = Mismatch
                    ClosestMatch = CDbl(frm.cmb_FD_C3.Items(i)) * 0.000000001
                End If
            Next
            If (ClosestMatch > -0.5) Then TestFilter.C3 = ClosestMatch
            frm.cmb_FD_C3.Text = CStr(1000000000.0 * TestFilter.C3)
        End If

        If (1 = Filter.C4_Restrict) Then
            SmallestError = 1.0E+15
            ClosestMatch = -1
            For i = 0 To frm.cmb_FD_C4.Items.Count - 1
                Mismatch = CDbl(frm.cmb_FD_C4.Items(i)) * 0.000000001 - TestFilter.C4
                If (Mismatch < 0) Then Mismatch = -Mismatch

                If (Mismatch < SmallestError) Then
                    SmallestError = Mismatch
                    ClosestMatch = CDbl(frm.cmb_FD_C4.Items(i)) * 0.000000001
                End If
            Next
            If (ClosestMatch > -0.5) Then TestFilter.C4 = ClosestMatch
            frm.cmb_FD_C4.Text = CStr(1000000000.0 * TestFilter.C4)
        End If

        If (1 = Filter.R1_Restrict) Then
            SmallestError = 1.0E+15
            ClosestMatch = -1
            For i = 0 To frm.cmb_FD_R1.Items.Count - 1
                Mismatch = CDbl(frm.cmb_FD_R1.Items(i)) * 1000 - TestFilter.R1
                If (Mismatch < 0) Then Mismatch = -Mismatch

                If (Mismatch < SmallestError) Then
                    SmallestError = Mismatch
                    ClosestMatch = CDbl(frm.cmb_FD_R1.Items(i)) * 1000
                End If
            Next
            If (ClosestMatch > -0.5) Then TestFilter.R1 = ClosestMatch
            frm.cmb_FD_R1.Text = CStr(0.001 * TestFilter.R1)
        End If

        If (1 = Filter.R2_Restrict) Then
            SmallestError = 1.0E+15
            ClosestMatch = -1
            For i = 0 To frm.cmb_FD_R2.Items.Count - 1
                Mismatch = CDbl(frm.cmb_FD_R2.Items(i)) * 1000 - TestFilter.R2
                If (Mismatch < 0) Then Mismatch = -Mismatch

                If (Mismatch < SmallestError) Then
                    SmallestError = Mismatch
                    ClosestMatch = CDbl(frm.cmb_FD_R2.Items(i)) * 1000
                End If
            Next
            If (ClosestMatch > -0.5) Then TestFilter.R2 = ClosestMatch
            frm.cmb_FD_R2.Text = CStr(0.001 * TestFilter.R2)
        End If

        If (1 = Filter.R3_Restrict) Then
            SmallestError = 1.0E+15
            ClosestMatch = -1
            For i = 0 To frm.cmb_FD_R3.Items.Count - 1
                Mismatch = CDbl(frm.cmb_FD_R3.Items(i)) * 1000 - TestFilter.R3
                If (Mismatch < 0) Then Mismatch = -Mismatch

                If (Mismatch < SmallestError) Then
                    SmallestError = Mismatch
                    ClosestMatch = CDbl(frm.cmb_FD_R3.Items(i)) * 1000
                End If
            Next
            If (ClosestMatch > -0.5) Then TestFilter.R3 = ClosestMatch
            frm.cmb_FD_R3.Text = CStr(0.001 * TestFilter.R3)
        End If

        If (1 = Filter.R4_Restrict) Then
            SmallestError = 1.0E+15
            ClosestMatch = -1
            For i = 0 To frm.cmb_FD_R4.Items.Count - 1
                Mismatch = CDbl(frm.cmb_FD_R4.Items(i)) * 1000 - TestFilter.R4
                If (Mismatch < 0) Then Mismatch = -Mismatch

                If (Mismatch < SmallestError) Then
                    SmallestError = Mismatch
                    ClosestMatch = CDbl(frm.cmb_FD_R4.Items(i)) * 1000
                End If
            Next
            If (ClosestMatch > -0.5) Then TestFilter.R4 = ClosestMatch
            frm.cmb_FD_R4.Text = CStr(0.001 * TestFilter.R4)
        End If


        If Not (DesignFilterInputs) Then Return False

        Filter = TestFilter

        If Filter.C1 < 0 Then Filter.C1 = 0
        If Filter.C2 < 0 Then Filter.C2 = 0
        If Filter.C3 < 0 Then Filter.C3 = 0
        If Filter.C4 < 0 Then Filter.C4 = 0
        If Filter.R1 < 0 Then Filter.R1 = 0
        If Filter.R2 < 0 Then Filter.R2 = 0
        If Filter.R3 < 0 Then Filter.R3 = 0
        If Filter.R4 < 0 Then Filter.R4 = 0

        'Format the Filter Constants and place them into the TextBox
        frm.txtbox_FD_T2.Text = Filter.T2.ToString("0.####e0")
        frm.txtbox_FD_T2_Frequency.Text = (1 / Filter.T2 / (2000 * Math.PI)).ToString("0.####e0")
        frm.txtbox_FD_A0.Text = Filter.A0.ToString("0.####e0")

        If Filter.Order > 1 Then
            frm.txtbox_FD_T1.Text = Filter.T1.ToString("0.####e0")
            frm.txtbox_FD_T1_Frequency.Text = (1 / Filter.T1 / (2000 * Math.PI)).ToString("0.####e0")
            frm.txtbox_FD_A1.Text = Filter.A1.ToString("0.####e0")
        Else
            frm.txtbox_FD_T1.Text = 0
            frm.txtbox_FD_T1_Frequency.Text = "n/a"
            frm.txtbox_FD_A1.Text = 0
        End If

        If Filter.Order > 2 Then
            frm.txtbox_FD_T3.Text = Filter.T3.ToString("0.####e0")
            frm.txtbox_FD_T3_Frequency.Text = (1 / Filter.T3 / (2000 * Math.PI)).ToString("0.####e0")
            frm.txtbox_FD_A2.Text = Filter.A2.ToString("0.####e0")
        Else
            frm.txtbox_FD_T3.Text = 0
            frm.txtbox_FD_T3_Frequency.Text = "n/a"
            frm.txtbox_FD_A2.Text = 0
        End If

        If Filter.Order > 3 Then
            frm.txtbox_FD_T4.Text = Filter.T4.ToString("0.####e0")
            frm.txtbox_FD_T4_Frequency.Text = (1 / Filter.T4 / (2000 * Math.PI)).ToString("0.####e0")
            frm.txtbox_FD_A3.Text = Filter.A3.ToString("0.####e0")
        Else
            frm.txtbox_FD_T4.Text = 0
            frm.txtbox_FD_T4_Frequency.Text = "n/a"
            frm.txtbox_FD_A3.Text = 0
        End If

        If Filter.Type = "Ideal NonComponent" Then
            frm.txtbox_Diagram_C1.Text = Filter.A0
            frm.txtbox_Diagram_C2.Text = Filter.A1
            frm.txtbox_Diagram_C3.Text = Filter.A2
            frm.txtbox_Diagram_C4.Text = Filter.A3

            frm.txtbox_Diagram_R1.Text = Filter.T2
            frm.txtbox_Diagram_R2.Text = 0
            frm.txtbox_Diagram_R3.Text = 0
            frm.txtbox_Diagram_R4.Text = 0
        Else
            frm.txtbox_Diagram_C1.Text = Filter.C1 * 1000000000.0#
            frm.txtbox_Diagram_C2.Text = Filter.C2 * 1000000000.0#
            frm.txtbox_Diagram_C3.Text = Filter.C3 * 1000000000.0#
            frm.txtbox_Diagram_C4.Text = Filter.C4 * 1000000000.0#

            frm.txtbox_Diagram_R1.Text = Filter.R1 / 1000
            frm.txtbox_Diagram_R2.Text = Filter.R2 / 1000
            frm.txtbox_Diagram_R3.Text = Filter.R3 / 1000
            frm.txtbox_Diagram_R4.Text = Filter.R4 / 1000
        End If

    End Function

    Function GetFilterValues(ByRef frm As TIPLLatinumForm) As LoopFilter
        Dim x As Double

        'Get Filter values from the Textboxes and format correct
        GetFilterValues.VCOMult = Convert.ToDouble(frm.txtbox_Diagram_LoopDiv.Text)
        GetFilterValues.Kpd = Convert.ToDouble(frm.cmb_Diagram_Kpd.Text) * 0.001
        GetFilterValues.Fpd = Convert.ToDouble(frm.txtbox_Diagram_Fpd.Text) * 1000000.0#
        GetFilterValues.Kvco = Convert.ToDouble(frm.txtbox_Diagram_Kvco.Text) * 1000000.0#
        GetFilterValues.VCOCap = Convert.ToDouble(frm.txtbox_Diagram_VCOCap.Text) * 0.000000000001
        If (frm.txtbox_diagram_VCODIV_DivOrMultSign.Text = "x") Then
            GetFilterValues.D = 1.0 / Convert.ToDouble(frm.txtbox_Diagram_VCODiv.Text)
        Else
            GetFilterValues.D = Convert.ToDouble(frm.txtbox_Diagram_VCODiv.Text)
        End If


        GetFilterValues.N = Convert.ToDouble(frm.txtbox_Diagram_PLL_N.Text)
        If frm.txtbox_Diagram_LoopDiv.Visible Then
            If frm.txtbox_Diagram_LoopDiv_DivOrMultSign.Text = "x" Then
                GetFilterValues.N = GetFilterValues.N / Convert.ToDouble(frm.txtbox_Diagram_LoopDiv.Text)
            Else
                GetFilterValues.N = GetFilterValues.N * Convert.ToDouble(frm.txtbox_Diagram_LoopDiv.Text)
            End If
        End If
        GetFilterValues.BW = Convert.ToDouble(frm.txtbox_FD_BW.Text)
        If GetFilterValues.BW < 0.0001 Then
            GetFilterValues.BW = 0.0001
            frm.txtbox_FD_BW.Text = "0.0001"
        ElseIf GetFilterValues.BW > GetFilterValues.Fpd / 2000 Then
            GetFilterValues.BW = GetFilterValues.Fpd / 2000
            frm.txtbox_FD_BW.Text = CStr(GetFilterValues.BW)
        End If
        GetFilterValues.Phi = Convert.ToDouble(frm.txtbox_FD_PM.Text)
        If GetFilterValues.Phi > 89 Then
            GetFilterValues.Phi = 89
            frm.txtbox_FD_PM.Text = "89"
        ElseIf GetFilterValues.Phi < 1 Then
            GetFilterValues.Phi = 1
            frm.txtbox_FD_PM.Text = "1"
        End If
        GetFilterValues.Gamma = Convert.ToDouble(frm.txtbox_FD_GA.Text)

        GetFilterValues.T31 = Convert.ToDouble(frm.txtbox_FD_T31.Text)
        If GetFilterValues.T31 < 0 Then
            GetFilterValues.T31 = 0
            frm.txtbox_FD_T31.Text = "0"
        ElseIf (GetFilterValues.T31 > 99) And (frm.cmb_FD_FilterType.Text = "Passive") Then
            GetFilterValues.T31 = 99
            frm.txtbox_FD_T31.Text = "99"
        End If
        GetFilterValues.T43 = Convert.ToDouble(frm.txtbox_FD_T43.Text)
        If GetFilterValues.T43 < 0 Then
            GetFilterValues.T43 = 0
            frm.txtbox_FD_T43.Text = "0"
        ElseIf (GetFilterValues.T43 > 99) Then
            GetFilterValues.T43 = 1
            frm.txtbox_FD_T43.Text = "99"
        End If

        GetFilterValues.AmpGain = Convert.ToDouble(frm.txtbox_FD_AmpGain.Text)
        If GetFilterValues.AmpGain < 1 Then
            GetFilterValues.AmpGain = 1
        End If

        'Get the Filter Order from the ComboBox
        If frm.cmb_FD_FilterOrder.Text = "2nd Order" Then
            GetFilterValues.Order = 2
        ElseIf frm.cmb_FD_FilterOrder.Text = "3rd Order" Then
            GetFilterValues.Order = 3
        Else
            GetFilterValues.Order = 4
        End If

        'Get the Filter Type
        GetFilterValues.Type = frm.cmb_FD_FilterType.Text

        If frm.cmb_FD_CapValueStep.Text = "Ideal" Then
            GetFilterValues.CapTol = 0
        ElseIf frm.cmb_FD_CapValueStep.Text = "1%" Then
            GetFilterValues.CapTol = 1
        ElseIf frm.cmb_FD_CapValueStep.Text = "2%" Then
            GetFilterValues.CapTol = 2
        ElseIf frm.cmb_FD_CapValueStep.Text = "5%" Then
            GetFilterValues.CapTol = 5
        ElseIf frm.cmb_FD_CapValueStep.Text = "10%" Then
            GetFilterValues.CapTol = 10
        Else
            GetFilterValues.CapTol = 20
        End If

        x = Convert.ToDouble(frm.txtbox_FD_MinHighOrderCap.Text) * 0.000000000001
        GetFilterValues.MinHighOrderCap = RoundToStandardValue(x, GetFilterValues.CapTol)
        If GetFilterValues.MinHighOrderCap < x - 0.0000000000001 Then
            GetFilterValues.MinHighOrderCap = RoundToStandardValue(x * (100.0 + 1.0 * GetFilterValues.CapTol) / 100, GetFilterValues.CapTol)
        End If
        If GetFilterValues.MinHighOrderCap < 0 Then
            GetFilterValues.MinHighOrderCap = 0
            frm.txtbox_FD_MinHighOrderCap.Text = "0"
        End If


        If frm.cmb_FD_ResistorValueStep.Text = "Ideal" Then
            GetFilterValues.ResTol = 0
        ElseIf frm.cmb_FD_ResistorValueStep.Text = "1%" Then
            GetFilterValues.ResTol = 1
        ElseIf frm.cmb_FD_ResistorValueStep.Text = "2%" Then
            GetFilterValues.ResTol = 2
        ElseIf frm.cmb_FD_ResistorValueStep.Text = "5%" Then
            GetFilterValues.ResTol = 5
        ElseIf frm.cmb_FD_ResistorValueStep.Text = "10%" Then
            GetFilterValues.ResTol = 10
        Else
            GetFilterValues.ResTol = 20
        End If


        If ("Ideal NonComponent" = frm.cmb_FD_FilterType.Text) Then
            GetFilterValues.C1 = CDbl(frm.txtbox_Diagram_C1.Text)
            GetFilterValues.C2 = CDbl(frm.txtbox_Diagram_C2.Text)
            GetFilterValues.C3 = CDbl(frm.txtbox_Diagram_C3.Text)
            GetFilterValues.C4 = CDbl(frm.txtbox_Diagram_C4.Text)
            GetFilterValues.R1 = CDbl(frm.txtbox_Diagram_R1.Text)
            GetFilterValues.R2 = 0
            GetFilterValues.R3 = 0
            GetFilterValues.R4 = 0
        Else

            If frm.txtbox_Diagram_C1.Text = "" Then
                GetFilterValues.C1 = 0
            Else
                GetFilterValues.C1 = CDbl(frm.txtbox_Diagram_C1.Text) * 0.000000001
            End If

            If frm.txtbox_Diagram_C2.Text = "" Then
                GetFilterValues.C2 = 0
            Else
                GetFilterValues.C2 = CDbl(frm.txtbox_Diagram_C2.Text) * 0.000000001
            End If

            If frm.txtbox_Diagram_C3.Text = "" Then
                GetFilterValues.C3 = 0
            Else
                GetFilterValues.C3 = CDbl(frm.txtbox_Diagram_C3.Text) * 0.000000001
            End If

            If frm.txtbox_Diagram_C4.Text = "" Then
                GetFilterValues.C4 = 0
            Else
                GetFilterValues.C4 = CDbl(frm.txtbox_Diagram_C4.Text) * 0.000000001
            End If

            If frm.txtbox_Diagram_R1.Text = "" Then
                GetFilterValues.R1 = 0
            Else
                GetFilterValues.R1 = CDbl(frm.txtbox_Diagram_R1.Text) * 1000
            End If

            If frm.txtbox_Diagram_R2.Text = "" Then
                GetFilterValues.R2 = 0
            Else
                GetFilterValues.R2 = CDbl(frm.txtbox_Diagram_R2.Text) * 1000
            End If

            If frm.txtbox_Diagram_R3.Text = "" Then
                GetFilterValues.R3 = 0
            Else
                GetFilterValues.R3 = CDbl(frm.txtbox_Diagram_R3.Text) * 1000
            End If

            If frm.txtbox_Diagram_R4.Text = "" Then
                GetFilterValues.R4 = 0
            Else
                GetFilterValues.R4 = CDbl(frm.txtbox_Diagram_R4.Text) * 1000
            End If

            If GetFilterValues.Order < 4 Then
                GetFilterValues.R4 = 0
                GetFilterValues.C4 = 0
            End If

            If GetFilterValues.Order < 3 Then
                GetFilterValues.R3 = 0
                GetFilterValues.C3 = 0
            End If

            If GetFilterValues.Order < 2 Then
                GetFilterValues.R1 = 0
                GetFilterValues.C1 = 0
            End If

            If GetFilterValues.Type <> "Active Type A" Then
                GetFilterValues.R1 = 0
            End If

        End If

        GetFilterValues.C1_Restrict = 0
        GetFilterValues.C2_Restrict = 0
        GetFilterValues.C3_Restrict = 0
        GetFilterValues.C4_Restrict = 0
        GetFilterValues.R1_Restrict = 0
        GetFilterValues.R2_Restrict = 0
        GetFilterValues.R3_Restrict = 0
        GetFilterValues.R4_Restrict = 0


    End Function

End Module