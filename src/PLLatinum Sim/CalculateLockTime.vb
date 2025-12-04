' PLLatinum Sim - PLL Simulation and Design Tool
' Copyright © 2025 Texas Instruments Incorporated - https://www.ti.com/
' SPDX-License-Identifier: MPL-2.0
' 
' This Source Code Form is subject to the terms of the Mozilla Public
' License, v. 2.0. If a copy of the MPL was not distributed with this
' file, You can obtain one at https://mozilla.org/MPL/2.0/.

Module CalculateLockTime
    Structure LockTimeParameters

        '   Frequency/Phase Disturbance & Tolerance
        Dim Fstart As Double
        Dim Fstop As Double
        Dim PhaseDisturbance As Double
        Dim FTol As Double
        Dim Ptol As Double
        Dim PeakFrequency As Double
        Dim ScalingFactor As Double
        Dim PositiveSwitch As Boolean

        '   Performance Metrics
        Dim Phase_PeakPhase As Double
        Dim Phase_PeakTime As Double
        Dim Phase_LockTime As Double
        Dim Phase_TotalLockTime As Double

        Dim Freq_PeakFreq As Double
        Dim Freq_PeakTime As Double
        Dim Freq_LockTime As Double
        Dim Freq_TotalLockTime As Double

        '   Display Options
        Dim TotalRange As Double
        Dim Range As Double
        Dim StartRow As Integer
        Dim DisplayStartTime As Double
        Dim DisplayStartPoint As Integer
        Dim NumPoints As Integer
        Dim TimeStep As Double

        '   Time Trackers
        Dim PeakTime As Double
        Dim LockTime As Double
        Dim StartTime As Double
        Dim VCOCalTime As Double
        Dim FastlockTimeOut As Double
        Dim FastlockGlitch As Double
        Dim Fsmclk As Double

        '   VCO Calibration
        Dim VCOCAL_ENABLE As Boolean
        Dim VCOCAL_FSTART As Double
        Dim VCOCAL_VCOCORE_FREQUENCYOVERLAP_ENABLE As Boolean
        Dim VCOCAL_VCOCORE_FIRSTCORESTARTUP_ENABLE As Boolean
        Dim VCOCAL_VCOCORE_INSTANTSLEWING_ENABLE As Boolean
        Dim VCOCAL_VCOCORE_LASTCOREOVERSHOOT_ENABLE As Boolean
        Dim VCOCAL_VCOCORE_START As Integer
        Dim VCOCAL_VCOCORE_STOP As Integer
        Dim VCOCAL_DIVANDCONQURER_ENABLE As Boolean
        Dim VCOCAL_NUMCORES As Integer

        Dim VCOCAL_VCOCORE_STARTUP() As Double
        Dim VCOCAL_VCOCORE_SLOPE() As Double
        Dim VCOCAL_VCOCORE_FINAL() As Double
        Dim VCOCAL_ERROR() As Double
        Dim VCOCAL_VCOCORE_FMIN() As Double
        Dim VCOCAL_VCOCORE_FMAX() As Double

        '   Discrete Lock Time Parameters
        Dim DiscreteLT_Enable As Boolean
        Dim DiscreteLT_ShowAllPoints As Boolean
        Dim DiscreteLT_Mismatch As Double
        Dim DiscreteLT_TriState As Double
        Dim DiscreteLT_MinOnTime As Double
        Dim DiscreteLT_NonIdeal_EN As Boolean
        Dim DiscreteLT_NonIdeal_Fmin As Double
        Dim DiscreteLT_NonIdeal_Fmax As Double
        Dim DiscreteLT_NonIdeal_KvcoMin As Double
        Dim DiscreteLT_NonIdeal_KvcoMax As Double
        Dim DiscreteLT_NonIdeal_CPKneeMin As Double
        Dim DiscreteLT_NonIdeal_CPKneeMax As Double
        Dim DiscreteLT_FastLockTimeout As Double
        Dim NdivPhase As Double
        Dim VCOPhase As Double

        Dim V1 As Double
        Dim V2 As Double
        Dim V3 As Double
        Dim V4 As Double
        Dim V1old As Double
        Dim V2old As Double
        Dim V3old As Double
        Dim V4old As Double

        Dim Fvco As Double
        Dim FvcoOld As Double

        Dim PhaseYaxisMax As Double
        Dim PhaseYaxisMin As Double

        Dim PhaseYaxisMax2 As Double
        Dim PhaseYaxisMin2 As Double

    End Structure

    Function GetLockTimeParameters(ByRef frm As TIPLLatinumForm) As LockTimeParameters
        Dim i As Integer, DelimiterPosition As Integer, Buffer As String, VCOCoreBuffer As String, NumCores As Integer
        Dim ListVCOCalStartUp() As String, ListVCOCalSlope() As String, ListVCOCalFinal() As String, ListVCOCalError() As String

        If (frm.txtbox_diagram_VCODIV_DivOrMultSign.Text = "x") Then
            GetLockTimeParameters.ScalingFactor = CDbl(frm.txtbox_Diagram_LoopDiv.Text)
        Else
            GetLockTimeParameters.ScalingFactor = 1.0 / CDbl(frm.txtbox_Diagram_VCODiv.Text)
        End If

        If (frm.txtbox_Diagram_LoopDiv_DivOrMultSign.Text = "x") Then
            GetLockTimeParameters.ScalingFactor = GetLockTimeParameters.ScalingFactor * CDbl(frm.txtbox_Diagram_LoopDiv.Text)
        Else
            GetLockTimeParameters.ScalingFactor = GetLockTimeParameters.ScalingFactor / CDbl(frm.txtbox_Diagram_LoopDiv.Text)
        End If

        GetLockTimeParameters.Fstop = Convert.ToDouble(frm.txtbox_LT_FinalFrequency.Text) * 1000000.0# / GetLockTimeParameters.ScalingFactor
        GetLockTimeParameters.Fstart = Convert.ToDouble(frm.txtbox_LT_StartFrequency.Text) * 1000000.0# / GetLockTimeParameters.ScalingFactor

        GetLockTimeParameters.Fvco = GetLockTimeParameters.Fstart
        GetLockTimeParameters.FvcoOld = GetLockTimeParameters.Fstart

        GetLockTimeParameters.PhaseDisturbance = Convert.ToDouble(frm.txtbox_LT_PhaseDisturbance.Text) / 360




        If (GetLockTimeParameters.Fstop < GetLockTimeParameters.Fstart + 0.5) Then
            GetLockTimeParameters.PositiveSwitch = False
            GetLockTimeParameters.Freq_PeakFreq = 1000000000000.0
        Else
            GetLockTimeParameters.PositiveSwitch = True
            GetLockTimeParameters.Freq_PeakFreq = -1000000000000.0
        End If

        GetLockTimeParameters.Freq_PeakTime = 0
        GetLockTimeParameters.Phase_PeakPhase = 0
        GetLockTimeParameters.Freq_PeakTime = 0

        GetLockTimeParameters.FTol = Convert.ToDouble(frm.txtbox_LT_SettleTolerance.Text) / GetLockTimeParameters.ScalingFactor
        GetLockTimeParameters.Ptol = Convert.ToDouble(frm.txtbox_LT_SettleTolerance_Phase.Text) / 360 / GetLockTimeParameters.ScalingFactor

        GetLockTimeParameters.DiscreteLT_Enable = False
        If frm.btn_LT_CalculateDiscreteLT.Text = "Calculating ..." Then
            GetLockTimeParameters.DiscreteLT_Enable = True
        End If

        GetLockTimeParameters.DiscreteLT_ShowAllPoints = frm.chkbox_LT_DiscreteModel_ShowCalculatedPoints.Checked
        GetLockTimeParameters.DiscreteLT_NonIdeal_EN = frm.chkbox_LT_DiscreteModel_NonIdealModeling.Checked

        If GetLockTimeParameters.DiscreteLT_NonIdeal_EN Then
            GetLockTimeParameters.DiscreteLT_Mismatch = frm.txtbox_LT_DiscreteModel_Mismatch.Text * 0.01
            If GetLockTimeParameters.DiscreteLT_Mismatch > 0.99 Then GetLockTimeParameters.DiscreteLT_Mismatch = 0.99
            If GetLockTimeParameters.DiscreteLT_Mismatch < -0.99 Then GetLockTimeParameters.DiscreteLT_Mismatch = -0.99
            GetLockTimeParameters.DiscreteLT_TriState = frm.txtbox_LT_DiscreteModel_CPLeakage.Text * 0.000000001
            GetLockTimeParameters.DiscreteLT_MinOnTime = frm.txtbox_LT_DiscreteModel_MinOnTime.Text * 0.000000000001
            GetLockTimeParameters.DiscreteLT_NonIdeal_Fmin = frm.txtbox_LT_DiscreteModel_Nonlinear_Fmin.Text * 1000000.0
            If CDbl(frm.txtbox_LT_DiscreteModel_Nonlinear_Fmax.Text) < 1 Then
                GetLockTimeParameters.DiscreteLT_NonIdeal_Fmax = 1000000000000.0
            Else
                GetLockTimeParameters.DiscreteLT_NonIdeal_Fmax = frm.txtbox_LT_DiscreteModel_Nonlinear_Fmax.Text * 1000000.0
            End If
            GetLockTimeParameters.DiscreteLT_NonIdeal_KvcoMin = frm.txtbox_LT_DiscreteModel_Nonlinear_KvcoMin.Text * 1000000.0
            GetLockTimeParameters.DiscreteLT_NonIdeal_KvcoMax = frm.txtbox_LT_DiscreteModel_Nonlinear_KvcoMax.Text * 1000000.0
            GetLockTimeParameters.DiscreteLT_NonIdeal_CPKneeMin = frm.txtbox_LT_DiscreteModel_Nonlinear_CPKneeMin.Text * 1000000.0
            GetLockTimeParameters.DiscreteLT_NonIdeal_CPKneeMax = frm.txtbox_LT_DiscreteModel_Nonlinear_CPKneeMax.Text * 1000000.0
        Else
            GetLockTimeParameters.DiscreteLT_Mismatch = 0
            GetLockTimeParameters.DiscreteLT_TriState = 0
            GetLockTimeParameters.DiscreteLT_MinOnTime = 0
            GetLockTimeParameters.DiscreteLT_NonIdeal_Fmin = 0
            GetLockTimeParameters.DiscreteLT_NonIdeal_Fmax = 0
            GetLockTimeParameters.DiscreteLT_NonIdeal_KvcoMin = 0
            GetLockTimeParameters.DiscreteLT_NonIdeal_KvcoMax = 0
            GetLockTimeParameters.DiscreteLT_NonIdeal_CPKneeMin = 0
            GetLockTimeParameters.DiscreteLT_NonIdeal_CPKneeMax = 0
            GetLockTimeParameters.DiscreteLT_Mismatch = 0
            GetLockTimeParameters.PhaseYaxisMax2 = 1000
            GetLockTimeParameters.PhaseYaxisMin2 = -1000
        End If

        GetLockTimeParameters.TotalRange = Convert.ToDouble(frm.txtbox_LT_Xmax.Text) * 0.000001
        GetLockTimeParameters.Range = Convert.ToDouble(frm.txtbox_LT_Xmax.Text) * 0.000001
        GetLockTimeParameters.NumPoints = Convert.ToDouble(frm.txtbox_LT_Points.Text)
        GetLockTimeParameters.DisplayStartPoint = 0
        If frm.chkbox_LT_Fastlock_EN.Checked Then
            GetLockTimeParameters.FastlockTimeOut = Convert.ToDouble(frm.txtbox_LT_Fastlock_TOC.Text) * 0.000001
        Else
            GetLockTimeParameters.FastlockTimeOut = 0
        End If
        If Not (frm.chkbox_LT_Fastlock_EN.Checked) Or (1 <> frm.cmb_LT_FastLock_Optimize.SelectedIndex) Then
            GetLockTimeParameters.DiscreteLT_FastLockTimeout = 0
        Else
            '   Put -1 for a flag to say to calculate discrete lock time with optimal timeout
            GetLockTimeParameters.DiscreteLT_FastLockTimeout = -1

        End If


        GetLockTimeParameters.Fsmclk = Convert.ToDouble(frm.txtbox_Diagram_Fpd.Text) * 1000000.0
        GetLockTimeParameters.FastlockGlitch = Convert.ToDouble(frm.txtbox_LT_Fastlock_Glitch.Text) * 1000
        GetLockTimeParameters.VCOCAL_ENABLE = frm.chkbox_LT_VCOCAL_Enable.Checked
        GetLockTimeParameters.VCOCAL_VCOCORE_FREQUENCYOVERLAP_ENABLE = frm.chkbox_LT_VCOCAL_VCOCORE_FrequencyOverlap.Checked
        GetLockTimeParameters.VCOCAL_ENABLE = frm.chkbox_LT_VCOCAL_Enable.Checked
        GetLockTimeParameters.VCOCAL_VCOCORE_FREQUENCYOVERLAP_ENABLE = frm.chkbox_LT_VCOCAL_VCOCORE_FrequencyOverlap.Checked
        GetLockTimeParameters.VCOCAL_VCOCORE_INSTANTSLEWING_ENABLE = frm.chkbox_LT_VCOCAL_VCOCORE_InstantSlewing.Checked
        GetLockTimeParameters.VCOCAL_VCOCORE_LASTCOREOVERSHOOT_ENABLE = frm.chkbox_LT_VCOCAL_VCOCORE_LastCoreOvershoot.Checked
        GetLockTimeParameters.VCOCAL_VCOCORE_FIRSTCORESTARTUP_ENABLE = frm.chkbox_LT_VCOCAL_VCOCORE_FirstCoreStartup.Checked
        GetLockTimeParameters.VCOCAL_DIVANDCONQURER_ENABLE = frm.chkbox_LT_VCOCAL_DivideAndConquer.Checked


        If frm.chkbox_Diagram_MultiCoreVCO.Checked Then
            NumCores = frm.cmb_Diagram_VCOCoreSel.Items.Count
        Else
            NumCores = 1
            GetLockTimeParameters.VCOCAL_VCOCORE_START = 0
            GetLockTimeParameters.VCOCAL_VCOCORE_STOP = 0
            GetLockTimeParameters.VCOCAL_VCOCORE_FREQUENCYOVERLAP_ENABLE = False
            GetLockTimeParameters.VCOCAL_VCOCORE_FREQUENCYOVERLAP_ENABLE = False
            GetLockTimeParameters.VCOCAL_VCOCORE_INSTANTSLEWING_ENABLE = False
            GetLockTimeParameters.VCOCAL_VCOCORE_LASTCOREOVERSHOOT_ENABLE = False
            GetLockTimeParameters.VCOCAL_VCOCORE_FIRSTCORESTARTUP_ENABLE = False

        End If

        frm.txtbox_LT_VCOCal_CoreNum.Text = NumCores

        '   Get the Frequency Ranges for Each Core
        GetLockTimeParameters.VCOCAL_NUMCORES = NumCores

        ReDim GetLockTimeParameters.VCOCAL_VCOCORE_FMIN(NumCores)
        ReDim GetLockTimeParameters.VCOCAL_VCOCORE_FMAX(NumCores)
        ReDim GetLockTimeParameters.VCOCAL_VCOCORE_STARTUP(NumCores)
        ReDim GetLockTimeParameters.VCOCAL_VCOCORE_SLOPE(NumCores)
        ReDim GetLockTimeParameters.VCOCAL_VCOCORE_FINAL(NumCores)
        ReDim GetLockTimeParameters.VCOCAL_ERROR(NumCores)
        Dim FvcoCoreMax As Double, FvcoCoreMin As Double

        ListVCOCalStartUp = (frm.txtbox_LT_VCOCAL_CoreStart.Text).Split("&")
        ListVCOCalSlope = (frm.txtbox_LT_VCOCAL_Slope.Text).Split("&")
        ListVCOCalFinal = (frm.txtbox_LT_VCOCAL_FinalCal.Text).Split("&")
        ListVCOCalError = (frm.txtbox_LT_VCOCAL_Error.Text).Split("&")
        For i = 0 To NumCores - 1
            If (i < ListVCOCalStartUp.Count) Then
                GetLockTimeParameters.VCOCAL_VCOCORE_STARTUP(i) = Convert.ToDouble(ListVCOCalStartUp(i)) * 0.000001
            Else
                GetLockTimeParameters.VCOCAL_VCOCORE_STARTUP(i) = Convert.ToDouble(ListVCOCalStartUp(0)) * 0.000001
            End If
            If GetLockTimeParameters.VCOCAL_VCOCORE_STARTUP(i) < 0 Then GetLockTimeParameters.VCOCAL_VCOCORE_STARTUP(i) = 0

            If (i < ListVCOCalSlope.Count) Then
                GetLockTimeParameters.VCOCAL_VCOCORE_SLOPE(i) = Convert.ToDouble(ListVCOCalSlope(i)) * 0.000000000001
            Else
                GetLockTimeParameters.VCOCAL_VCOCORE_SLOPE(i) = Convert.ToDouble(ListVCOCalSlope(0)) * 0.000000000001
            End If
            If GetLockTimeParameters.VCOCAL_VCOCORE_SLOPE(i) < 0 Then GetLockTimeParameters.VCOCAL_VCOCORE_SLOPE(i) = 0

            If (i < ListVCOCalFinal.Count) Then
                GetLockTimeParameters.VCOCAL_VCOCORE_FINAL(i) = Convert.ToDouble(ListVCOCalFinal(i)) * 0.000001
            Else
                GetLockTimeParameters.VCOCAL_VCOCORE_FINAL(i) = Convert.ToDouble(ListVCOCalFinal(0)) * 0.000001
            End If
            If GetLockTimeParameters.VCOCAL_VCOCORE_FINAL(i) < 0 Then GetLockTimeParameters.VCOCAL_VCOCORE_FINAL(i) = 0

            If (i < ListVCOCalError.Count) Then
                GetLockTimeParameters.VCOCAL_ERROR(i) = Convert.ToDouble(ListVCOCalError(i)) * 1000000.0
            Else
                GetLockTimeParameters.VCOCAL_ERROR(i) = Convert.ToDouble(ListVCOCalError(0)) * 1000000.0
            End If
            If GetLockTimeParameters.VCOCAL_ERROR(i) < 0 Then GetLockTimeParameters.VCOCAL_ERROR(i) = 0
        Next

        '   Figure out the Core Ranges
        FvcoCoreMin = 1.0E+15
        FvcoCoreMax = -1
        VCOCoreBuffer = frm.txtbox_LT_VCOCAL_CoreRanges.Text
        For i = 0 To NumCores - 1
            DelimiterPosition = InStr(VCOCoreBuffer, "-") - 1
            If DelimiterPosition < 1 Then Exit For
            Buffer = Left(VCOCoreBuffer, DelimiterPosition)
            If IsNumeric(Buffer) Then
                GetLockTimeParameters.VCOCAL_VCOCORE_FMIN(i) = CDbl(Buffer) * 1000000
            Else
                Exit For
            End If
            VCOCoreBuffer = Right(VCOCoreBuffer, Len(VCOCoreBuffer) - DelimiterPosition - 1)

            DelimiterPosition = InStr(VCOCoreBuffer, "&") - 1
            If Not (IsNumeric(Buffer)) Then
                Exit For
            ElseIf DelimiterPosition < 1 Then
                GetLockTimeParameters.VCOCAL_VCOCORE_FMAX(i) = CDbl(VCOCoreBuffer) * 1000000.0
            Else
                Buffer = Left(VCOCoreBuffer, DelimiterPosition)
                GetLockTimeParameters.VCOCAL_VCOCORE_FMAX(i) = CDbl(Buffer) * 1000000.0
                VCOCoreBuffer = Right(VCOCoreBuffer, Len(VCOCoreBuffer) - DelimiterPosition - 1)
            End If

            If (GetLockTimeParameters.VCOCAL_VCOCORE_FMIN(i) < FvcoCoreMin) Then
                FvcoCoreMin = GetLockTimeParameters.VCOCAL_VCOCORE_FMIN(i)
            End If

            If (GetLockTimeParameters.VCOCAL_VCOCORE_FMAX(i) > FvcoCoreMax) Then
                FvcoCoreMax = GetLockTimeParameters.VCOCAL_VCOCORE_FMAX(i)
            End If
        Next

        '   If (1) VCO Calibration Enabled, (2) MultiCore VCO Model, (3) Frequency Range Outside of VCO Ranges,   Then Truncate Ranges

        If GetLockTimeParameters.VCOCAL_ENABLE And (GetLockTimeParameters.VCOCAL_NUMCORES > 1) Then
            If (GetLockTimeParameters.Fstart < FvcoCoreMin) Then
                GetLockTimeParameters.Fstart = FvcoCoreMin
                frm.txtbox_LT_StartFrequency.Text = CStr(FvcoCoreMin * GetLockTimeParameters.ScalingFactor / 1000000.0)
            End If
            If (GetLockTimeParameters.Fstart > FvcoCoreMax) Then
                GetLockTimeParameters.Fstart = FvcoCoreMax
                frm.txtbox_LT_StartFrequency.Text = CStr(FvcoCoreMax * GetLockTimeParameters.ScalingFactor / 1000000.0)
            End If

            If (GetLockTimeParameters.Fstop < FvcoCoreMin) Then
                GetLockTimeParameters.Fstop = FvcoCoreMin
                frm.txtbox_LT_FinalFrequency.Text = CStr(FvcoCoreMin * GetLockTimeParameters.ScalingFactor / 1000000.0)
            End If
            If (GetLockTimeParameters.Fstop > FvcoCoreMax) Then
                GetLockTimeParameters.Fstop = FvcoCoreMax
                frm.txtbox_LT_FinalFrequency.Text = CStr(FvcoCoreMax * GetLockTimeParameters.ScalingFactor / 1000000.0)
            End If

        End If


        '   Figure out the Calibration Start Freqency
        If (frm.cmb_LT_VCOCAL_CalStart_Type.SelectedIndex = 1) Or (frm.cmb_LT_VCOCAL_CalStart_Type.SelectedIndex = 3) Then
            GetLockTimeParameters.VCOCAL_FSTART = Convert.ToDouble(frm.txtbox_LT_VCOCAL_VCOCalStart.Text) * 1000000.0#
            If GetLockTimeParameters.VCOCAL_FSTART > FvcoCoreMax Then
                GetLockTimeParameters.VCOCAL_FSTART = FvcoCoreMax
                frm.txtbox_LT_VCOCAL_VCOCalStart.Text = CStr(FvcoCoreMax / 1000000.0)
            End If
            If GetLockTimeParameters.VCOCAL_FSTART < FvcoCoreMin Then
                GetLockTimeParameters.VCOCAL_FSTART = FvcoCoreMin
                '        frm.txtbox_LT_VCOCAL_VCOCalStart.Text = CStr(FvcoCoreMin / 1000000.0)
            End If
        ElseIf (frm.cmb_LT_VCOCAL_CalStart_Type.SelectedIndex = 2) Or (frm.cmb_LT_VCOCAL_CalStart_Type.SelectedIndex = 4) Then
            If GetLockTimeParameters.Fstart > GetLockTimeParameters.Fstop Then
                GetLockTimeParameters.VCOCAL_FSTART = GetLockTimeParameters.Fstop + Convert.ToDouble(frm.txtbox_LT_VCOCAL_VCOCalStart.Text) * 1000000.0#
            Else
                GetLockTimeParameters.VCOCAL_FSTART = GetLockTimeParameters.Fstop - Convert.ToDouble(frm.txtbox_LT_VCOCAL_VCOCalStart.Text) * 1000000.0#
            End If

            If GetLockTimeParameters.VCOCAL_FSTART < 0 Then
                GetLockTimeParameters.VCOCAL_FSTART = 0
            End If
        Else
            GetLockTimeParameters.VCOCAL_FSTART = GetLockTimeParameters.Fstart
        End If



        '   Figure out starting VCO Core.  Start with the suggested core, but change if not valid
        GetLockTimeParameters.VCOCAL_VCOCORE_START = frm.cmb_LT_VCOCal_StartCore.SelectedIndex
        If NumCores = 1 Then GetLockTimeParameters.VCOCAL_VCOCORE_START = 0

        If (GetLockTimeParameters.VCOCAL_VCOCORE_FMIN(GetLockTimeParameters.VCOCAL_VCOCORE_START) > GetLockTimeParameters.VCOCAL_FSTART + 0.00001) Or (GetLockTimeParameters.VCOCAL_VCOCORE_FMAX(GetLockTimeParameters.VCOCAL_VCOCORE_START) < GetLockTimeParameters.VCOCAL_FSTART - 0.00001) Then
            '   Find the first Valid Core
            For i = 0 To NumCores - 1
                If (GetLockTimeParameters.VCOCAL_VCOCORE_FMIN(i) < GetLockTimeParameters.VCOCAL_FSTART + 0.0001) And (GetLockTimeParameters.VCOCAL_VCOCORE_FMAX(i) > GetLockTimeParameters.VCOCAL_FSTART - 0.0001) Then
                    GetLockTimeParameters.VCOCAL_VCOCORE_START = i
                    Exit For
                End If
            Next
        End If

        '   Figure out Stop VCO Core.  Try the current core, but change if not valid
        GetLockTimeParameters.VCOCAL_VCOCORE_STOP = frm.cmb_Diagram_VCOCoreSel.SelectedIndex
        If NumCores = 1 Then GetLockTimeParameters.VCOCAL_VCOCORE_STOP = 0

        If (GetLockTimeParameters.VCOCAL_VCOCORE_FMIN(GetLockTimeParameters.VCOCAL_VCOCORE_STOP) > GetLockTimeParameters.Fstop + 0.00001) Or (GetLockTimeParameters.VCOCAL_VCOCORE_FMAX(GetLockTimeParameters.VCOCAL_VCOCORE_STOP) < GetLockTimeParameters.Fstop - 0.00001) Then
            '   Find the first Valid Core
            For i = 0 To NumCores - 1
                If (GetLockTimeParameters.VCOCAL_VCOCORE_FMIN(i) < GetLockTimeParameters.Fstop - 0.0001) And (GetLockTimeParameters.VCOCAL_VCOCORE_FMAX(i) > GetLockTimeParameters.Fstop - 0.0001) Then
                    GetLockTimeParameters.VCOCAL_VCOCORE_STOP = i
                    Exit For
                End If
            Next
        End If


        GetLockTimeParameters.StartRow = 16

        GetLockTimeParameters.VCOCalTime = 0
        GetLockTimeParameters.TimeStep = GetLockTimeParameters.Range / (GetLockTimeParameters.NumPoints - 1)
        GetLockTimeParameters.DisplayStartTime = 0

        GetLockTimeParameters.PhaseYaxisMax = -1000000000000.0
        GetLockTimeParameters.PhaseYaxisMin = 1000000000000.0
        GetLockTimeParameters.PhaseYaxisMax2 = -1000000000000.0
        GetLockTimeParameters.PhaseYaxisMin2 = 1000000000000.0



    End Function

    Sub GraphLockTime_VCO_Calibration(ByRef frm As TIPLLatinumForm, ByRef ltparameters As LockTimeParameters, ByRef LockTimeSheet As Object, DoGraph As Boolean)
        Dim dF As Double, t As Double, dt As Double, i As Integer, CoreStep As Integer

        Dim CurrentCore As Integer, SumVariableTime As Double, SumFixedTime As Double, LastCoreChangeTime As Double
        Dim F As Double, FstopEndVCOCal As Double, FstopEndVCOCal_Core As Double
        Dim CalSteps As Long, Fmin As Double, Fmax As Double, StepTime As Double, SumStepTime As Double
        Dim ChartPointX, ChartPointY As Double
        Dim LastCoreOvershootDone As Boolean

        Dim LockTimeArray(ltparameters.NumPoints + 1, 15)



        '   Figure out the Frequency at the End of the VCO Calibration
        If ltparameters.Fstop < ltparameters.VCOCAL_FSTART Then
            FstopEndVCOCal = ltparameters.Fstop - ltparameters.VCOCAL_ERROR(ltparameters.VCOCAL_VCOCORE_STOP)
            If ltparameters.VCOCAL_VCOCORE_LASTCOREOVERSHOOT_ENABLE Then
                FstopEndVCOCal_Core = ltparameters.VCOCAL_VCOCORE_FMIN(ltparameters.VCOCAL_VCOCORE_STOP)
            Else
                FstopEndVCOCal_Core = FstopEndVCOCal
            End If
            ltparameters.PositiveSwitch = False
            CoreStep = -1
            ltparameters.Freq_PeakFreq = 1000000000000.0
        Else
            FstopEndVCOCal = ltparameters.Fstop + ltparameters.VCOCAL_ERROR(ltparameters.VCOCAL_VCOCORE_STOP)

            If ltparameters.VCOCAL_VCOCORE_LASTCOREOVERSHOOT_ENABLE Then
                FstopEndVCOCal_Core = ltparameters.VCOCAL_VCOCORE_FMAX(ltparameters.VCOCAL_VCOCORE_STOP)
            Else
                FstopEndVCOCal_Core = FstopEndVCOCal
            End If
            ltparameters.PositiveSwitch = True
            CoreStep = 1
            ltparameters.Freq_PeakFreq = -1000000000000.0
            '  ltparameters.VCOCAL_VCOCORE_INSTANTSLEWING_ENABLE = False
        End If



        '   *** Calculate the VCO Calibration Time 
        '   Figure out the Number of Core Changes and Frequency Error Introduced by Start Core Delays
        SumVariableTime = 0
        SumFixedTime = 0

        '   Go through the cores
        For i = ltparameters.VCOCAL_VCOCORE_START To ltparameters.VCOCAL_VCOCORE_STOP Step CoreStep

            '   Add Up CoreStartup Times
            If ltparameters.VCOCAL_VCOCORE_FIRSTCORESTARTUP_ENABLE Or (i <> ltparameters.VCOCAL_VCOCORE_START) Then
                SumFixedTime = SumFixedTime + ltparameters.VCOCAL_VCOCORE_STARTUP(i)
            End If

            '   Add Core startup time for last core if instant core slewing
            If (i = ltparameters.VCOCAL_VCOCORE_STOP) And (ltparameters.VCOCAL_VCOCORE_INSTANTSLEWING_ENABLE) Then
                SumFixedTime = SumFixedTime + ltparameters.VCOCAL_VCOCORE_STARTUP(i)
            End If

            '   Add Variable Times for First Core Slewing, Frequency Overlap, and Full Cores Slewed Accross
            If (False = ltparameters.VCOCAL_VCOCORE_INSTANTSLEWING_ENABLE) Then
                '   Figure Out how much change over the frequency Core
                If ltparameters.PositiveSwitch Then
                    If (i = ltparameters.VCOCAL_VCOCORE_STOP) Then
                        Fmax = FstopEndVCOCal_Core
                    ElseIf ltparameters.VCOCAL_VCOCORE_FREQUENCYOVERLAP_ENABLE Then
                        Fmax = ltparameters.VCOCAL_VCOCORE_FMAX(i)
                    End If

                    If (i = ltparameters.VCOCAL_VCOCORE_START) Then
                        Fmin = ltparameters.VCOCAL_FSTART
                    ElseIf ltparameters.VCOCAL_VCOCORE_FREQUENCYOVERLAP_ENABLE Then
                        Fmin = ltparameters.VCOCAL_VCOCORE_FMIN(i)
                    Else
                        Fmin = Fmax
                    End If

                Else
                    If (i = ltparameters.VCOCAL_VCOCORE_STOP) Then
                        Fmin = FstopEndVCOCal_Core
                    Else
                        Fmin = ltparameters.VCOCAL_VCOCORE_FMIN(i)
                    End If

                    If (i = ltparameters.VCOCAL_VCOCORE_START) Then
                        Fmax = ltparameters.VCOCAL_FSTART
                    ElseIf ltparameters.VCOCAL_VCOCORE_FREQUENCYOVERLAP_ENABLE Then
                        Fmax = ltparameters.VCOCAL_VCOCORE_FMAX(i)
                    Else
                        Fmax = Fmin
                    End If


                End If
                SumVariableTime = SumVariableTime + ltparameters.VCOCAL_VCOCORE_SLOPE(i) * (Fmax - Fmin)
            End If

        Next

        '   Correct Fixed Time for Final Calibration
        SumFixedTime = SumFixedTime + ltparameters.VCOCAL_VCOCORE_FINAL(ltparameters.VCOCAL_VCOCORE_STOP)

        '   Correct Variable Time for Overshoot on Last Core
        If ltparameters.VCOCAL_VCOCORE_LASTCOREOVERSHOOT_ENABLE Then
            SumVariableTime = SumVariableTime + Math.Abs(FstopEndVCOCal - FstopEndVCOCal_Core) * ltparameters.VCOCAL_VCOCORE_SLOPE(ltparameters.VCOCAL_VCOCORE_STOP)
        End If

        '   Calculate and Display Total Calibration Time, round to the nearest 0.1 us if this makes sense, else round to nearest Fsmclk cycle
        ltparameters.VCOCalTime = SumVariableTime + SumFixedTime

        '   Fix Up for Graphing and display
        t = 0
        dt = ltparameters.Range / (ltparameters.NumPoints - 1)

        If (ltparameters.VCOCalTime > 0.000001) And (Math.Abs(Math.Round(0.0000001 * ltparameters.Fsmclk) - 0.0000001 * ltparameters.Fsmclk) < 0.000001) And (Math.Abs(Math.Round(10000000.0 * dt) - 10000000.0 * dt) < 0.000001) Then
            '   dt and 1/Fsmclk are both multiples of 0.1 us and Calibration time is >1 us
            ltparameters.VCOCalTime = Math.Round(ltparameters.VCOCalTime * 10000000.0) / 10000000.0
        Else
            '   Round to the nearest Fsmclk cycle
            ltparameters.VCOCalTime = Math.Round(ltparameters.VCOCalTime * ltparameters.Fsmclk) / ltparameters.Fsmclk
        End If
        '   *** Graph the VCO Calibration


        If ltparameters.VCOCAL_DIVANDCONQURER_ENABLE Then

            '   --- Divide and Conquer
            dF = ltparameters.VCOCAL_ERROR(ltparameters.VCOCAL_VCOCORE_STOP)
            If dF < 1 Then dF = 1
            Fmin = ltparameters.VCOCAL_VCOCORE_FMIN(0)
            Fmax = ltparameters.VCOCAL_VCOCORE_FMAX(ltparameters.VCOCAL_NUMCORES - 1)

            CalSteps = CInt(Math.Log(Math.Abs(Fmax - Fmin) / dF) / Math.Log(2))
            If (CalSteps < 4) Then CalSteps = 4
            If (CalSteps > 100) Then CalSteps = 100
            F = (Fmin + Fmax) / 2

            SumStepTime = 0
            StepTime = (ltparameters.VCOCalTime - ltparameters.VCOCAL_VCOCORE_FINAL(ltparameters.VCOCAL_VCOCORE_STOP)) / CalSteps


            For i = 0 To ltparameters.NumPoints - 1
                t = i * dt
                If t > ltparameters.VCOCalTime - 0.000000000001 Then Exit For
                SumStepTime = SumStepTime + dt


                If (SumStepTime > StepTime) Then
                    SumStepTime = 0
                    If (F > FstopEndVCOCal) Then
                        Fmax = F
                        F = (F + Fmin) / 2

                    Else
                        Fmin = F
                        F = (F + Fmax) / 2
                    End If
                End If


                '   Graph points
                If DoGraph Then
                    If (i = 0) Then
                        ChartPointX = 0
                        ChartPointY = ltparameters.Fstart * ltparameters.ScalingFactor
                    Else
                        ChartPointX = t * 1000000.0#
                        ChartPointY = ltparameters.ScalingFactor * Int(F / ltparameters.VCOCAL_ERROR(ltparameters.VCOCAL_VCOCORE_STOP)) * ltparameters.VCOCAL_ERROR(ltparameters.VCOCAL_VCOCORE_STOP) * 0.000001
                    End If

                    frm.chart_LT_Primary.Series("Analog Model").Points.AddXY(ChartPointX, ChartPointY)
                    If frm.MenuItem_Data_ExportDataToExcel.Checked Then
                        LockTimeArray(i, 0) = ChartPointX
                        LockTimeArray(i, 1) = ChartPointY
                        LockTimeArray(i, 4) = 0

                    End If
                    frm.chart_LT_Secondary.Series("Analog Model").Points.AddXY(ChartPointX, 0)

                    If ltparameters.DiscreteLT_Enable Then
                        ChartPointX = t * 1000000.0#
                        ChartPointY = F * 0.000001 * ltparameters.ScalingFactor

                        frm.chart_LT_Primary.Series("Discrete Model").Points.AddXY(ChartPointX, ChartPointY)
                        frm.chart_LT_Secondary.Series("Discrete Model").Points.AddXY(ChartPointX, 0)
                        frm.chart_LT_Secondary.Series("CP On Time").Points.AddXY(ChartPointX, 0)

                        If frm.MenuItem_Data_ExportDataToExcel.Checked Then
                            LockTimeArray(i, 9) = ChartPointX
                            LockTimeArray(i, 10) = ChartPointY
                            LockTimeArray(i, 11) = 0

                            LockTimeArray(i, 12) = 0
                            LockTimeArray(i, 13) = 0
                            LockTimeArray(i, 14) = 0
                            LockTimeArray(i, 15) = 0
                            LockTimeArray(i, 16) = 0

                        End If
                    End If


                End If

                '   Check for Peak Time
                If (ltparameters.PositiveSwitch And (ChartPointY * 1000000.0 > ltparameters.Freq_PeakFreq)) Or ((ltparameters.PositiveSwitch = False) And (ChartPointY * 1000000.0 < ltparameters.Freq_PeakFreq)) Then
                    ltparameters.Freq_PeakFreq = ChartPointY * 1000000.0
                    ltparameters.Freq_PeakTime = ChartPointX / 1000000.0
                End If

            Next i
        Else

            '   --- Linear Graph
            F = ltparameters.VCOCAL_FSTART
            LastCoreChangeTime = 0
            CurrentCore = ltparameters.VCOCAL_VCOCORE_START



            LastCoreOvershootDone = False
            For i = 0 To ltparameters.NumPoints - 1
                t = i * dt
                If t > ltparameters.VCOCalTime - 0.000000000001 Then Exit For

                If (ltparameters.VCOCAL_VCOCORE_SLOPE(CurrentCore) < 1.0E-20) Then
                    dF = 1.0E-20
                ElseIf (ltparameters.VCOCAL_FSTART < ltparameters.Fstop) Then
                    dF = dt / ltparameters.VCOCAL_VCOCORE_SLOPE(CurrentCore)
                Else
                    dF = -dt / ltparameters.VCOCAL_VCOCORE_SLOPE(CurrentCore)
                End If

                '   If Outside Last Core Change time, then Check for a core change and modify the frequencyOutside the last Core change Time
                If (t > ltparameters.VCOCAL_VCOCORE_STARTUP(CurrentCore) + LastCoreChangeTime) Or ((CurrentCore = ltparameters.VCOCAL_VCOCORE_START) And (False = ltparameters.VCOCAL_VCOCORE_FIRSTCORESTARTUP_ENABLE)) Then
                    If ltparameters.VCOCAL_VCOCORE_INSTANTSLEWING_ENABLE Then
                        '   If at first core or last core, apply slope, otherwise switch to next core, be aware dF will reverse and also stop at target
                        If (CurrentCore = ltparameters.VCOCAL_VCOCORE_START) Then
                            If (dF < 0) Then
                                If (F + dF < ltparameters.VCOCAL_VCOCORE_FMIN(CurrentCore)) And (CurrentCore > ltparameters.VCOCAL_VCOCORE_STOP) Then
                                    LastCoreChangeTime = t - (ltparameters.VCOCAL_VCOCORE_FMIN(CurrentCore) - F) * ltparameters.VCOCAL_VCOCORE_SLOPE(CurrentCore)
                                    CurrentCore = CurrentCore - 1
                                End If
                            Else
                                If (F + dF > ltparameters.VCOCAL_VCOCORE_FMAX(CurrentCore)) And (CurrentCore < ltparameters.VCOCAL_VCOCORE_STOP) Then
                                    LastCoreChangeTime = t - (ltparameters.VCOCAL_VCOCORE_FMAX(CurrentCore) - F) * ltparameters.VCOCAL_VCOCORE_SLOPE(CurrentCore)
                                    CurrentCore = CurrentCore + 1
                                End If
                            End If
                            F = F + dF
                        ElseIf (CurrentCore = ltparameters.VCOCAL_VCOCORE_STOP) Then
                            dF = -dF

                            '   Do final Overshoot of Last Core
                            If LastCoreOvershootDone = False Then
                                LastCoreOvershootDone = True
                                LastCoreChangeTime = LastCoreChangeTime + ltparameters.VCOCAL_VCOCORE_STARTUP(CurrentCore)
                                If ltparameters.VCOCAL_VCOCORE_STOP > ltparameters.VCOCAL_VCOCORE_START Then
                                    F = ltparameters.VCOCAL_VCOCORE_FMAX(CurrentCore)
                                Else
                                    F = ltparameters.VCOCAL_VCOCORE_FMIN(CurrentCore)
                                End If
                            End If


                            F = F + dF

                            '   Ensure that final ramp does not go beyond target frequency
                            If (dF < 0) And (F < FstopEndVCOCal) Then
                                F = FstopEndVCOCal
                            ElseIf (dF > 0) And (F > FstopEndVCOCal) Then
                                F = FstopEndVCOCal
                            End If

                        Else
                            If ltparameters.VCOCAL_VCOCORE_FIRSTCORESTARTUP_ENABLE Or (t > dt / 2) Then
                                LastCoreChangeTime = LastCoreChangeTime + ltparameters.VCOCAL_VCOCORE_STARTUP(CurrentCore)
                            End If
                            If (CurrentCore > ltparameters.VCOCAL_VCOCORE_STOP) Then
                                F = ltparameters.VCOCAL_VCOCORE_FMIN(CurrentCore)
                                CurrentCore = CurrentCore - 1
                            Else
                                F = ltparameters.VCOCAL_VCOCORE_FMAX(CurrentCore)
                                CurrentCore = CurrentCore + 1
                            End If

                        End If

                    Else
                        If (dF < 0) Then
                            '   Apply Core Overlap
                            If (F + dF < ltparameters.VCOCAL_VCOCORE_FMIN(CurrentCore)) And (CurrentCore > ltparameters.VCOCAL_VCOCORE_STOP) Then
                                If ltparameters.VCOCAL_VCOCORE_FREQUENCYOVERLAP_ENABLE Then
                                    F = F + ltparameters.VCOCAL_VCOCORE_FMAX(CurrentCore - 1) - ltparameters.VCOCAL_VCOCORE_FMIN(CurrentCore)
                                End If
                                LastCoreChangeTime = t - (ltparameters.VCOCAL_VCOCORE_FMAX(CurrentCore - 1) - F) * ltparameters.VCOCAL_VCOCORE_SLOPE(CurrentCore)
                                CurrentCore = CurrentCore - 1
                            End If
                        Else
                            '   Apply Core Overlap
                            If (F + dF > ltparameters.VCOCAL_VCOCORE_FMAX(CurrentCore)) And (CurrentCore < ltparameters.VCOCAL_VCOCORE_STOP) Then
                                If ltparameters.VCOCAL_VCOCORE_FREQUENCYOVERLAP_ENABLE Then
                                    F = F + ltparameters.VCOCAL_VCOCORE_FMIN(CurrentCore + 1) - ltparameters.VCOCAL_VCOCORE_FMAX(CurrentCore)
                                End If
                                LastCoreChangeTime = t - (ltparameters.VCOCAL_VCOCORE_FMIN(CurrentCore + 1) - F) * ltparameters.VCOCAL_VCOCORE_SLOPE(CurrentCore)
                                CurrentCore = CurrentCore + 1
                            End If
                        End If
                        F = F + dF
                    End If
                End If

                '   Start AmpCal if Final Frequency
                '   Force to final frequency if exceeded
                If (False = ltparameters.VCOCAL_VCOCORE_LASTCOREOVERSHOOT_ENABLE) Then
                    If (ltparameters.Fstop > ltparameters.VCOCAL_FSTART) And (F > FstopEndVCOCal) Then
                        F = FstopEndVCOCal
                    ElseIf (ltparameters.Fstop < ltparameters.VCOCAL_FSTART) And (F < FstopEndVCOCal) Then
                        F = FstopEndVCOCal
                    End If
                Else
                    If (ltparameters.Fstop > ltparameters.VCOCAL_FSTART) And (F > FstopEndVCOCal_Core) Then
                        F = FstopEndVCOCal_Core
                    ElseIf (ltparameters.Fstop < ltparameters.VCOCAL_FSTART) And (F < FstopEndVCOCal_Core) Then
                        F = FstopEndVCOCal_Core
                    End If
                End If


                If DoGraph Then

                    ChartPointX = t * 1000000.0#
                    '   Always start with first frequency, regardless of instant core slewing
                    If (i = 0) Then
                        ChartPointY = ltparameters.ScalingFactor * ltparameters.Fstart * 0.000001
                    Else
                        ChartPointY = ltparameters.ScalingFactor * Int(F / ltparameters.VCOCAL_ERROR(ltparameters.VCOCAL_VCOCORE_STOP)) * ltparameters.VCOCAL_ERROR(ltparameters.VCOCAL_VCOCORE_STOP) * 0.000001
                    End If

                    '   Check for Peak Time
                    If (ltparameters.PositiveSwitch And (ChartPointY * 1000000.0 > ltparameters.Freq_PeakFreq)) Or ((ltparameters.PositiveSwitch = False) And (ChartPointY * 1000000.0 < ltparameters.Freq_PeakFreq)) Then
                        ltparameters.Freq_PeakFreq = ChartPointY * 1000000.0
                        ltparameters.Freq_PeakTime = ChartPointX / 1000000.0
                    End If


                    frm.chart_LT_Primary.Series("Analog Model").Points.AddXY(ChartPointX, ChartPointY)
                    If frm.MenuItem_Data_ExportDataToExcel.Checked Then
                        LockTimeArray(i, 0) = ChartPointX
                        LockTimeArray(i, 1) = ChartPointY
                        LockTimeArray(i, 4) = 0
                    End If
                    frm.chart_LT_Secondary.Series("Analog Model").Points.AddXY(ChartPointX, 0)

                    If ltparameters.DiscreteLT_Enable Then

                        frm.chart_LT_Primary.Series("Discrete Model").Points.AddXY(ChartPointX, ChartPointY)
                        frm.chart_LT_Secondary.Series("Discrete Model").Points.AddXY(ChartPointX, 0)
                        frm.chart_LT_Secondary.Series("CP On Time").Points.AddXY(ChartPointX, 0)

                        If frm.MenuItem_Data_ExportDataToExcel.Checked Then

                            LockTimeArray(i, 8) = ChartPointX
                            LockTimeArray(i, 9) = ChartPointY
                            LockTimeArray(i, 10) = 0

                            LockTimeArray(i, 11) = 0
                            LockTimeArray(i, 12) = 0
                            LockTimeArray(i, 13) = 0
                            LockTimeArray(i, 14) = 0
                            LockTimeArray(i, 15) = 0

                        End If
                    End If


                End If

            Next i
        End If

        If frm.MenuItem_Data_ExportDataToExcel.Checked Then
            LockTimeSheet.cells(1, 2) = (1000000.0 * ltparameters.VCOCalTime).ToString("####.#")
            LockTimeSheet.Range("A16").Resize(ltparameters.NumPoints + 1, 16).Value = LockTimeArray

        End If

        '   Now Pass on Information forward
        ltparameters.DisplayStartPoint = i
        ltparameters.Range = ltparameters.Range - ltparameters.VCOCalTime
        ltparameters.DisplayStartTime = ltparameters.DisplayStartPoint * dt
        ltparameters.StartTime = ltparameters.VCOCalTime
        ltparameters.Fstart = FstopEndVCOCal
        ltparameters.StartRow = ltparameters.StartRow + i

        ltparameters.Freq_TotalLockTime = ltparameters.VCOCalTime
        ltparameters.Phase_TotalLockTime = ltparameters.VCOCalTime


    End Sub

    Sub OptimizeFastLockFilter(ByRef Filter As LoopFilter, ByRef ltparameters As LockTimeParameters, Mode As Integer)
        Dim LockTime As Double, BestFilter As LoopFilter, BestLockTime As Double
        Dim iC2 As Integer, iC2Max As Integer, iC3 As Integer, iC3Max As Integer, iC4 As Integer, iC4Max As Integer
        Dim iR2 As Integer, iR2Max As Integer, iR3 As Integer, iR3Max As Integer, iR4 As Integer, iR4Max As Integer

        Dim Iteration As Integer
        Dim C2min As Double, C3min As Double, C4min As Double, R2min As Double, R3min As Double, R4min As Double
        Dim C2max As Double, C3max As Double, C4max As Double, R2max As Double, R3max As Double, R4max As Double

        '   Modes
        '   0:  Revert
        '   1:  FastLock TOC
        '   2:  R2
        '   3:  C2
        '   4:  R3,C3,R4, C4
        '   5:  All but C1

        If (1 = Mode) Then
            ltparameters.FastlockTimeOut = CalculateLockTime(ltparameters, Filter)
            Exit Sub
        End If


        BestLockTime = 1000000000000.0
        BestFilter = Filter

        For Iteration = 0 To 4
            If (Filter.Order < 4) Or (Mode < 4) Then
                iR4Max = 0
                iC4Max = 0
            Else
                iR4Max = 4
                iC4Max = 4
                R4min = Filter.R4 * (1.0 - 1.0 / 2 ^ Iteration)
                R4max = Filter.R4 * (1.0 + 1.0 / 2 ^ Iteration)
                C4min = Filter.C4 * (1.0 - 1.0 / 2 ^ Iteration)
                C4max = Filter.C4 * (1.0 + 1.0 / 2 ^ Iteration)
            End If

            If (Filter.Order < 3) Or (Mode < 4) Then
                iC3Max = 0
                iR3Max = 0
            Else
                iR3Max = 4
                iC3Max = 4
                R3min = Filter.R3 * (1.0 - 1.0 / 2 ^ Iteration)
                R3max = Filter.R3 * (1.0 + 1.0 / 2 ^ Iteration)
                C3min = Filter.C3 * (1.0 - 1.0 / 2 ^ Iteration)
                C3max = Filter.C3 * (1.0 + 1.0 / 2 ^ Iteration)
            End If

            If (2 = Mode) Or (5 = Mode) Then
                iR2Max = 4
                R2min = Filter.R2 * (1.0 - 1.0 / 2 ^ Iteration)
                R2max = Filter.R2 * (1.0 + 1.0 / 2 ^ Iteration)
            Else
                iR2Max = 0
            End If

            If (3 = Mode) And (5 = Mode) Then
                iC2Max = 4
                C2min = Filter.C2 * (1.0 - 1.0 / 2 ^ Iteration)
                C2max = Filter.C2 * (1.0 + 1.0 / 2 ^ Iteration)
            Else
                iC2Max = 0
            End If





            For iR2 = 0 To iR2Max
                If iR2Max > 0 Then Filter.R2 = R2min + iR2 * (R2max - R2min) / iR2Max
                For iR3 = 0 To iR3Max
                    If iR3Max > 0 Then Filter.R3 = R3min + iR3 * (R3max - R3min) / iR3Max
                    For iR4 = 0 To iR4Max
                        If iR4Max > 0 Then Filter.R4 = R4min + iR4 * (R4max - R4min) / iR4Max
                        For iC2 = 0 To iC2Max
                            If iC2Max > 0 Then Filter.C2 = C2min + iC2 * (C2max - C2min) / iC2Max
                            For iC3 = 0 To iC3Max
                                If iC3Max > 0 Then Filter.C3 = C3min + iC3 * (C3max - C3min) / iC3Max
                                For iC4 = 0 To iC4Max
                                    If iC4Max > 0 Then Filter.C4 = C4min + iC4 * (C4max - C4min) / iC4Max

                                    LockTime = CalculateLockTime(ltparameters, Filter)
                                    Filter.Type = BestFilter.Type  ' Needed because if filter is unstable, it becomes undefined

                                    If LockTime < BestLockTime Then
                                        BestLockTime = LockTime
                                        BestFilter = Filter
                                    End If
                                Next iC4
                            Next iC3
                        Next iC2
                    Next iR4
                Next iR3
            Next iR2

        Next Iteration

        Filter = BestFilter

    End Sub


    Function CalculateLockTime(ByRef ltparameters As LockTimeParameters, ByRef filter As LoopFilter) As Double
        Dim t As Double, i As Integer
        Dim Envelope As Double
        Dim A0 As Double, A1 As Double, A2 As Double, A3 As Double, A4 As Double
        Dim p0 As ComplexNumber, p1 As ComplexNumber, p2 As ComplexNumber, p3 As ComplexNumber
        Dim Epsilon As Double


        '   These are for a frequency disturbance
        Dim QF0 As ComplexNumber, QF1 As ComplexNumber, QF2 As ComplexNumber, QF3 As ComplexNumber, QFN As ComplexNumber

        '   These are for a phase disturbance
        Dim QP0 As ComplexNumber, QP1 As ComplexNumber, QP2 As ComplexNumber, QP3 As ComplexNumber, QPN As ComplexNumber




        If (Math.Abs(ltparameters.Fstart - ltparameters.Fstop) < Epsilon) And (Math.Abs(ltparameters.PhaseDisturbance) < Epsilon) Then Return 0
        If ("Infinite Bandwidth" = filter.Type) Then Return 0
        CalculateFilterCharacteristics(filter)
        If Not (filter.Stable) Then Return 1000000000000.0

        Epsilon = 0.000001

        '   Calculate the Closed Loop Poles from Filter Coefficients
        If filter.Order = 2 Then
            A4 = 0
            A3 = 1
            A2 = filter.A0 / filter.A1
            A0 = filter.Kvco * filter.AmpGain * filter.Fpd * filter.Kpd / (ltparameters.Fstop * filter.A1)
            A1 = filter.T2 * filter.Kvco * filter.AmpGain * filter.Fpd * filter.Kpd / (ltparameters.Fstop * filter.A1)

            Call PolyRoots(A0, A1, A2, A3, A4, p0, p1, p2, p3)

            QFN.real = filter.Fpd * filter.Kpd * filter.Kvco * filter.AmpGain * (ltparameters.Fstop - ltparameters.Fstart) / (ltparameters.Fstop * filter.A1)
            QFN.imag = 0

            QF0 = CDiv(QFN, CMult(CSub(p0, p1), CSub(p0, p2)))
            QF1 = CDiv(QFN, CMult(CSub(p1, p0), CSub(p1, p2)))
            QF2 = CDiv(QFN, CMult(CSub(p2, p0), CSub(p2, p1)))
            QF3.real = 0
            QF3.imag = 0

            QPN.real = filter.Kpd * filter.Kvco * filter.AmpGain * ltparameters.PhaseDisturbance / filter.A1
            QPN.imag = 0

            QP0 = CDiv(QPN, CMult(CSub(p0, p1), CSub(p0, p2)))
            QP1 = CDiv(QPN, CMult(CSub(p1, p0), CSub(p1, p2)))
            QP2 = CDiv(QPN, CMult(CSub(p2, p0), CSub(p2, p1)))
            QP3.real = 0
            QP3.imag = 0
        ElseIf filter.Order > 2 Then
            '   For 3rd Order, these equations are exact.  For 4th Order, throw away highest order coefficient (a5) and approximate as a 3rd order.
            A4 = 1
            A3 = filter.A1 / filter.A2
            A2 = filter.A0 / filter.A2
            A1 = filter.T2 * filter.Kvco * filter.AmpGain * filter.Fpd * filter.Kpd / (ltparameters.Fstop * filter.A2)
            A0 = filter.Fpd * filter.Kvco * filter.AmpGain * filter.Kpd / (ltparameters.Fstop * filter.A2)

            Call PolyRoots(A0, A1, A2, A3, A4, p0, p1, p2, p3)

            QFN.real = filter.Fpd * filter.Kpd * filter.Kvco * filter.AmpGain * (ltparameters.Fstop - ltparameters.Fstart) / (ltparameters.Fstop * filter.A2)
            QFN.imag = 0

            QF0 = CDiv(QFN, CMult(CMult(CSub(p0, p1), CSub(p0, p2)), CSub(p0, p3)))
            QF1 = CDiv(QFN, CMult(CMult(CSub(p1, p0), CSub(p1, p2)), CSub(p1, p3)))
            QF2 = CDiv(QFN, CMult(CMult(CSub(p2, p0), CSub(p2, p1)), CSub(p2, p3)))
            QF3 = CDiv(QFN, CMult(CMult(CSub(p3, p0), CSub(p3, p1)), CSub(p3, p2)))

            QPN.real = filter.Kpd * filter.Kvco * filter.AmpGain * ltparameters.PhaseDisturbance / filter.A2
            QPN.imag = 0

            QP0 = CDiv(QPN, CMult(CMult(CSub(p0, p1), CSub(p0, p2)), CSub(p0, p3)))
            QP1 = CDiv(QPN, CMult(CMult(CSub(p1, p0), CSub(p1, p2)), CSub(p1, p3)))
            QP2 = CDiv(QPN, CMult(CMult(CSub(p2, p0), CSub(p2, p1)), CSub(p2, p3)))
            QP3 = CDiv(QPN, CMult(CMult(CSub(p3, p0), CSub(p3, p1)), CSub(p0, p2)))
        Else
            Return 0
        End If

        '   Now Multiply by other stuff (1/p0+T2)
        QF0 = CMult(QF0, CAddR(CInv(p0), filter.T2))
        QP0 = CMult(QP0, CAddR(CMultR(p0, filter.T2), 1))

        QF1 = CMult(QF1, CAddR(CInv(p1), filter.T2))
        QP1 = CMult(QP1, CAddR(CMultR(p1, filter.T2), 1))

        If filter.Order > 1 Then
            QF2 = CMult(QF2, CAddR(CInv(p2), filter.T2))
            QP2 = CMult(QP2, CAddR(CMultR(p2, filter.T2), 1))
        End If

        If filter.Order > 2 Then
            QF3 = CMult(QF3, CAddR(CInv(p3), filter.T2))
            QP3 = CMult(QP3, CAddR(CMultR(p3, filter.T2), 1))
        End If

        '   Now clean up coefficients negative parts if they are really zero
        If Math.Abs(QF0.imag) < 0.0000000001 * Math.Abs(QF0.real) Then
            QF0.imag = 0
        End If

        If Math.Abs(QF1.imag) < 0.0000000001 * Math.Abs(QF1.real) Then
            QF1.imag = 0
        End If

        If Math.Abs(QF2.imag) < 0.0000000001 * Math.Abs(QF2.real) Then
            QF2.imag = 0
        End If

        If Math.Abs(QF3.imag) < 0.0000000001 * Math.Abs(QF3.real) Then
            QF3.imag = 0
        End If

        If Math.Abs(QP0.imag) < 0.0000000001 * Math.Abs(QP0.real) Then
            QP0.imag = 0
        End If

        If Math.Abs(QP1.imag) < 0.0000000001 * Math.Abs(QP1.real) Then
            QP1.imag = 0
        End If

        If Math.Abs(QP2.imag) < 0.0000000001 * Math.Abs(QP2.real) Then
            QP2.imag = 0
        End If

        If Math.Abs(QP3.imag) < 0.0000000001 * Math.Abs(QP3.real) Then
            QP3.imag = 0
        End If


        '   Calculate Analog Lock Time to Frequency
        A0 = 1  '   High lock time
        A1 = 0  '   Low lock time

        For i = 0 To 101
            t = (A0 + A1) / 2

            Envelope = 0

            If Math.Abs(ltparameters.Fstop - ltparameters.Fstart) > 0.0000000000001 Then
                Envelope = Envelope + CAbs(CMult(CExp(CMultR(p0, t)), QF0))
                Envelope = Envelope + CAbs(CMult(CExp(CMultR(p1, t)), QF1))
                If filter.Order > 1 Then
                    Envelope = Envelope + CAbs(CMult(CExp(CMultR(p2, t)), QF2))
                End If
                If filter.Order > 2 Then
                    Envelope = Envelope + CAbs(CMult(CExp(CMultR(p3, t)), QF3))
                End If
            End If

            If Envelope < ltparameters.FTol Then
                A0 = t
            Else
                A1 = t
            End If
        Next i

        Return (A0 + A1) / 2

    End Function


    Sub GraphLockTime_Analog(ByRef frm As TIPLLatinumForm, ByRef ltparameters As LockTimeParameters, ByRef filter As LoopFilter, ByRef LockTimeSheet As Object, DoGraph As Boolean)
        Dim t As Double, i As Integer
        Dim F As Double
        Dim A0 As Double, A1 As Double, A2 As Double, A3 As Double, A4 As Double
        Dim p0 As ComplexNumber, p1 As ComplexNumber, p2 As ComplexNumber, p3 As ComplexNumber
        Dim chartPointX, chartPointY As Double, Epsilon As Double
        Dim LastFrequency As Double, LastPhase As Double, LastEnvelope As Double

        Dim LockTimeArray(ltparameters.NumPoints - 1, 6) As Double

        '   These are for a frequency disturbance
        Dim QF0 As ComplexNumber, QF1 As ComplexNumber, QF2 As ComplexNumber, QF3 As ComplexNumber, QFN As ComplexNumber

        '   These are for a phase disturbance
        Dim QP0 As ComplexNumber, QP1 As ComplexNumber, QP2 As ComplexNumber, QP3 As ComplexNumber, QPN As ComplexNumber

        Dim FreqOffset As ComplexNumber, PhaseOffset As ComplexNumber
        Dim Envelope As Double

        Epsilon = 0.000001
        If (ltparameters.Range < Epsilon) Then Exit Sub

        '   Warn User to Calculate Discrete Lock time, if it is not already calculating
        If frm.btn_LT_CalculateDiscreteLT.Text <> "Calculating ..." Then frm.btn_LT_CalculateDiscreteLT.BackColor = Color.FromArgb(253, 205, 52)

        frm.grpbox_LT_DiscreteModel.Hide()
        frm.grpbox_LT_DiscreteModel_Phase.Hide()

        If ("Infinite Bandwidth" = filter.Type) Or (Math.Abs(ltparameters.Fstart - ltparameters.Fstop) < Epsilon) And (Math.Abs(ltparameters.PhaseDisturbance) < Epsilon) Then

            '   Initialize Starting Point
            For i = 0 To ltparameters.NumPoints - ltparameters.DisplayStartPoint
                t = ltparameters.DisplayStartTime - ltparameters.StartTime + i * ltparameters.TimeStep

                If DoGraph Then

                    'Plot Analog Freq
                    chartPointX = (t + ltparameters.StartTime) * 1000000.0#
                    chartPointY = (ltparameters.Fstop) * 0.000001 * ltparameters.ScalingFactor
                    frm.chart_LT_Primary.Series("Analog Model").Points.AddXY(chartPointX, chartPointY)
                    frm.chart_LT_Primary.Series("Envelope+").Points.AddXY(chartPointX, chartPointY)
                    frm.chart_LT_Primary.Series("Envelope-").Points.AddXY(chartPointX, chartPointY)
                    frm.chart_LT_Secondary.Series("Analog Model").Points.AddXY(chartPointX, ltparameters.PhaseDisturbance * 360)

                    If frm.MenuItem_Data_ExportDataToExcel.Checked Then
                        LockTimeArray(i, 0) = chartPointX
                        LockTimeArray(i, 1) = chartPointY
                        LockTimeArray(i, 2) = chartPointY
                        LockTimeArray(i, 3) = chartPointY
                        LockTimeArray(i, 4) = 0
                    End If

                End If
            Next i

            Exit Sub

        End If

        '   Calculate the Closed Loop Poles from Filter Coefficients
        If filter.Order = 2 Then
            A4 = 0
            A3 = 1
            A2 = filter.A0 / filter.A1
            A0 = filter.Kvco * filter.AmpGain * filter.Fpd * filter.Kpd / (ltparameters.Fstop * filter.A1)
            A1 = filter.T2 * filter.Kvco * filter.AmpGain * filter.Fpd * filter.Kpd / (ltparameters.Fstop * filter.A1)

            Call PolyRoots(A0, A1, A2, A3, A4, p0, p1, p2, p3)

            QFN.real = filter.Fpd * filter.Kpd * filter.Kvco * filter.AmpGain * (ltparameters.Fstop - ltparameters.Fstart) / (ltparameters.Fstop * filter.A1)
            QFN.imag = 0

            QF0 = CDiv(QFN, CMult(CSub(p0, p1), CSub(p0, p2)))
            QF1 = CDiv(QFN, CMult(CSub(p1, p0), CSub(p1, p2)))
            QF2 = CDiv(QFN, CMult(CSub(p2, p0), CSub(p2, p1)))
            QF3.real = 0
            QF3.imag = 0

            QPN.real = filter.Kpd * filter.Kvco * filter.AmpGain * ltparameters.PhaseDisturbance / filter.A1
            QPN.imag = 0

            QP0 = CDiv(QPN, CMult(CSub(p0, p1), CSub(p0, p2)))
            QP1 = CDiv(QPN, CMult(CSub(p1, p0), CSub(p1, p2)))
            QP2 = CDiv(QPN, CMult(CSub(p2, p0), CSub(p2, p1)))
            QP3.real = 0
            QP3.imag = 0
        ElseIf filter.Order > 2 Then
            '   For 3rd Order, these equations are exact.  For 4th Order, throw away highest order coefficient (a5) and approximate as a 3rd order.
            A4 = 1
            A3 = filter.A1 / filter.A2
            A2 = filter.A0 / filter.A2
            A1 = filter.T2 * filter.Kvco * filter.AmpGain * filter.Fpd * filter.Kpd / (ltparameters.Fstop * filter.A2)
            A0 = filter.Fpd * filter.Kvco * filter.AmpGain * filter.Kpd / (ltparameters.Fstop * filter.A2)

            Call PolyRoots(A0, A1, A2, A3, A4, p0, p1, p2, p3)

            QFN.real = filter.Fpd * filter.Kpd * filter.Kvco * filter.AmpGain * (ltparameters.Fstop - ltparameters.Fstart) / (ltparameters.Fstop * filter.A2)
            QFN.imag = 0

            QF0 = CDiv(QFN, CMult(CMult(CSub(p0, p1), CSub(p0, p2)), CSub(p0, p3)))
            QF1 = CDiv(QFN, CMult(CMult(CSub(p1, p0), CSub(p1, p2)), CSub(p1, p3)))
            QF2 = CDiv(QFN, CMult(CMult(CSub(p2, p0), CSub(p2, p1)), CSub(p2, p3)))
            QF3 = CDiv(QFN, CMult(CMult(CSub(p3, p0), CSub(p3, p1)), CSub(p3, p2)))

            QPN.real = filter.Kpd * filter.Kvco * filter.AmpGain * ltparameters.PhaseDisturbance / filter.A2
            QPN.imag = 0

            QP0 = CDiv(QPN, CMult(CMult(CSub(p0, p1), CSub(p0, p2)), CSub(p0, p3)))
            QP1 = CDiv(QPN, CMult(CMult(CSub(p1, p0), CSub(p1, p2)), CSub(p1, p3)))
            QP2 = CDiv(QPN, CMult(CMult(CSub(p2, p0), CSub(p2, p1)), CSub(p2, p3)))
            QP3 = CDiv(QPN, CMult(CMult(CSub(p3, p0), CSub(p3, p1)), CSub(p0, p2)))
        Else
            Exit Sub
        End If

        '   Now Multiply by other stuff (1/p0+T2)
        QF0 = CMult(QF0, CAddR(CInv(p0), filter.T2))
        QP0 = CMult(QP0, CAddR(CMultR(p0, filter.T2), 1))

        QF1 = CMult(QF1, CAddR(CInv(p1), filter.T2))
        QP1 = CMult(QP1, CAddR(CMultR(p1, filter.T2), 1))

        If filter.Order > 1 Then
            QF2 = CMult(QF2, CAddR(CInv(p2), filter.T2))
            QP2 = CMult(QP2, CAddR(CMultR(p2, filter.T2), 1))
        End If

        If filter.Order > 2 Then
            QF3 = CMult(QF3, CAddR(CInv(p3), filter.T2))
            QP3 = CMult(QP3, CAddR(CMultR(p3, filter.T2), 1))
        End If

        '   Now clean up coefficients negative parts if they are really zero
        If Math.Abs(QF0.imag) < 0.0000000001 * Math.Abs(QF0.real) Then
            QF0.imag = 0
        End If

        If Math.Abs(QF1.imag) < 0.0000000001 * Math.Abs(QF1.real) Then
            QF1.imag = 0
        End If

        If Math.Abs(QF2.imag) < 0.0000000001 * Math.Abs(QF2.real) Then
            QF2.imag = 0
        End If

        If Math.Abs(QF3.imag) < 0.0000000001 * Math.Abs(QF3.real) Then
            QF3.imag = 0
        End If

        If Math.Abs(QP0.imag) < 0.0000000001 * Math.Abs(QP0.real) Then
            QP0.imag = 0
        End If

        If Math.Abs(QP1.imag) < 0.0000000001 * Math.Abs(QP1.real) Then
            QP1.imag = 0
        End If

        If Math.Abs(QP2.imag) < 0.0000000001 * Math.Abs(QP2.real) Then
            QP2.imag = 0
        End If

        If Math.Abs(QP3.imag) < 0.0000000001 * Math.Abs(QP3.real) Then
            QP3.imag = 0
        End If

        '   Calculate Analog Lock Time to Frequency
        A0 = 1  '   High lock time
        A1 = 0  '   Low lock time

        For i = 0 To 101
            t = (A0 + A1) / 2

            Envelope = 0

            If Math.Abs(ltparameters.Fstop - ltparameters.Fstart) > 0.0000000000001 Then
                Envelope = Envelope + CAbs(CMult(CExp(CMultR(p0, t)), QF0))
                Envelope = Envelope + CAbs(CMult(CExp(CMultR(p1, t)), QF1))
                If filter.Order > 1 Then
                    Envelope = Envelope + CAbs(CMult(CExp(CMultR(p2, t)), QF2))
                End If
                If filter.Order > 2 Then
                    Envelope = Envelope + CAbs(CMult(CExp(CMultR(p3, t)), QF3))
                End If
            End If

            If Math.Abs(ltparameters.PhaseDisturbance) > 0.0000000000001 Then
                Envelope = Envelope + CAbs(CMult(CExp(CMultR(p0, t)), QP0))
                Envelope = Envelope + CAbs(CMult(CExp(CMultR(p1, t)), QP1))
                If filter.Order > 1 Then
                    Envelope = Envelope + CAbs(CMult(CExp(CMultR(p2, t)), QP2))
                End If
                If filter.Order > 2 Then
                    Envelope = Envelope + CAbs(CMult(CExp(CMultR(p3, t)), QP3))
                End If
            End If

            If Envelope < ltparameters.FTol Then
                A0 = t
            Else
                A1 = t
            End If
        Next i

        If (A0 + A1) / 2 > 0.000000001 Then
            ltparameters.Freq_LockTime = (A0 + A1) / 2 + ltparameters.StartTime - ltparameters.VCOCalTime
        End If


        '   Calculate Analog Lock Time to Phase
        A0 = 1  '   High lock time
        A1 = 0  '   Low lock time

        For i = 0 To 151
            If i < 102 Then
                t = (A0 + A1) / 2
            Else
                t = t + 0.000001
            End If

            PhaseOffset.real = ltparameters.PhaseDisturbance
            PhaseOffset.imag = 0
            PhaseOffset.real = CAbs(CAdd(PhaseOffset, CDiv(CMult(CExp(CMultR(p0, t)), QP0), p0)))
            PhaseOffset.real = CAbs(CAdd(PhaseOffset, CDiv(CMult(CExp(CMultR(p1, t)), QP1), p1)))
            If filter.Order > 1 Then
                PhaseOffset.real = CAbs(CAdd(PhaseOffset, CDiv(CMult(CExp(CMultR(p2, t)), QP2), p2)))
            End If
            If filter.Order > 2 Then
                PhaseOffset.real = CAbs(CAdd(PhaseOffset, CDiv(CMult(CExp(CMultR(p3, t)), QP3), p3)))
            End If

            PhaseOffset.imag = 0

            Envelope = 0

            If Math.Abs(ltparameters.Fstop - ltparameters.Fstart) > 0.0000000000001 Then
                Envelope = Envelope + CAbs(CDiv(CMult(CExp(CMultR(p0, t)), QF0), p0))
                Envelope = Envelope + CAbs(CDiv(CMult(CExp(CMultR(p1, t)), QF1), p1))
                If filter.Order > 1 Then
                    Envelope = Envelope + CAbs(CDiv(CMult(CExp(CMultR(p2, t)), QF2), p2))
                End If
                If filter.Order > 2 Then
                    Envelope = Envelope + CAbs(CDiv(CMult(CExp(CMultR(p3, t)), QF3), p3))
                End If
            End If

            If Math.Abs(ltparameters.PhaseDisturbance) > 0.0000000000001 Then
                Envelope = Envelope + CAbs(CDiv(CMult(CExp(CMultR(p0, t)), QF0), p0))
                Envelope = Envelope + CAbs(CDiv(CMult(CExp(CMultR(p1, t)), QF1), p1))
                If filter.Order > 1 Then
                    Envelope = Envelope + CAbs(CDiv(CMult(CExp(CMultR(p2, t)), QF2), p2))
                End If
                If filter.Order > 2 Then
                    Envelope = Envelope + CAbs(CDiv(CMult(CExp(CMultR(p3, t)), QF3), p3))
                End If
            End If

            If i < 102 Then
                If Math.Abs(Envelope) < ltparameters.Ptol Then
                    A0 = t
                Else
                    A1 = t
                End If
            ElseIf Math.Abs(Envelope * filter.Fpd / ltparameters.Fstop) > ltparameters.Ptol Then
                A0 = t
            End If
        Next i

        If A0 > 0.000000001 Then
            ltparameters.Phase_LockTime = A0 + ltparameters.StartTime - ltparameters.VCOCalTime
        End If


        '   *** Graph the Lock Time
        F = ltparameters.Fstop

        For i = 0 To ltparameters.NumPoints
            t = i * ltparameters.TimeStep

            If t > ltparameters.Range + ltparameters.TimeStep * 1.1 Then Exit For '   Go One point longer for FastLock

            FreqOffset.real = 0
            FreqOffset.imag = 0

            PhaseOffset.real = ltparameters.PhaseDisturbance
            PhaseOffset.imag = 0

            Envelope = 0

            If Math.Abs(ltparameters.Fstop - ltparameters.Fstart) > 0.0000000000001 Then
                Envelope = Envelope + CAbs(CMult(CExp(CMultR(p0, t)), QF0))
                FreqOffset = CAdd(FreqOffset, CMult(CExp(CMultR(p0, t)), QF0))
                PhaseOffset = CAdd(PhaseOffset, CDiv(CMult(CExp(CMultR(p0, t)), QF0), p0))

                Envelope = Envelope + CAbs(CMult(CExp(CMultR(p1, t)), QF1))
                FreqOffset = CAdd(FreqOffset, CMult(CExp(CMultR(p1, t)), QF1))
                PhaseOffset = CAdd(PhaseOffset, CDiv(CMult(CExp(CMultR(p1, t)), QF1), p1))

                If filter.Order > 1 Then
                    Envelope = Envelope + CAbs(CMult(CExp(CMultR(p2, t)), QF2))
                    FreqOffset = CAdd(FreqOffset, CMult(CExp(CMultR(p2, t)), QF2))
                    PhaseOffset = CAdd(PhaseOffset, CDiv(CMult(CExp(CMultR(p2, t)), QF2), p2))
                End If

                If filter.Order > 2 Then
                    Envelope = Envelope + CAbs(CMult(CExp(CMultR(p3, t)), QF3))
                    FreqOffset = CAdd(FreqOffset, CMult(CExp(CMultR(p3, t)), QF3))
                    PhaseOffset = CAdd(PhaseOffset, CDiv(CMult(CExp(CMultR(p3, t)), QF3), p3))
                End If
            End If

            If Math.Abs(ltparameters.PhaseDisturbance) > 0.0000000000001 Then
                Envelope = Envelope + CAbs(CMult(CExp(CMultR(p0, t)), QP0))
                FreqOffset = CAdd(FreqOffset, CMult(CExp(CMultR(p0, t)), QP0))
                PhaseOffset = CAdd(PhaseOffset, CDiv(CMult(CExp(CMultR(p0, t)), QP0), p0))

                Envelope = Envelope + CAbs(CMult(CExp(CMultR(p1, t)), QP1))
                FreqOffset = CAdd(FreqOffset, CMult(CExp(CMultR(p1, t)), QP1))
                PhaseOffset = CAdd(PhaseOffset, CDiv(CMult(CExp(CMultR(p1, t)), QP1), p1))

                If filter.Order > 1 Then
                    Envelope = Envelope + CAbs(CMult(CExp(CMultR(p2, t)), QP2))
                    FreqOffset = CAdd(FreqOffset, CMult(CExp(CMultR(p2, t)), QP2))
                    PhaseOffset = CAdd(PhaseOffset, CDiv(CMult(CExp(CMultR(p2, t)), QP2), p2))
                End If

                If filter.Order > 2 Then
                    Envelope = Envelope + CAbs(CMult(CExp(CMultR(p3, t)), QP3))
                    FreqOffset = CAdd(FreqOffset, CMult(CExp(CMultR(p3, t)), QP3))
                    PhaseOffset = CAdd(PhaseOffset, CDiv(CMult(CExp(CMultR(p3, t)), QP3), p3))
                End If
            End If

            '   Bail out if filter is unstable and FreqOffset>FreqChange
            If Math.Abs(FreqOffset.real) > 100000000000 Then
                ltparameters.Phase_LockTime = 1000000
                ltparameters.Freq_LockTime = 1000000
                Exit Sub
            End If

            If (t > ltparameters.Range + 0.000000000001) Then
                '   Record the last frequency, but then revert to the previous point and timestep and then exit
                LastFrequency = (F + FreqOffset.real) * ltparameters.ScalingFactor
                LastPhase = PhaseOffset.real
                LastEnvelope = Envelope
                i = i - 1
                t = t - ltparameters.TimeStep
                Exit For
            ElseIf DoGraph Then

                'Plot Analog Characteristisc
                chartPointX = (t + ltparameters.StartTime) * 1000000.0#
                chartPointY = (F + FreqOffset.real) * 0.000001 * ltparameters.ScalingFactor
                frm.chart_LT_Primary.Series("Analog Model").Points.AddXY(chartPointX, chartPointY)
                frm.chart_LT_Primary.Series("Envelope+").Points.AddXY(chartPointX, (F + Envelope) * 0.000001 * ltparameters.ScalingFactor)
                frm.chart_LT_Primary.Series("Envelope-").Points.AddXY(chartPointX, (F - Envelope) * 0.000001 * ltparameters.ScalingFactor)
                frm.chart_LT_Secondary.Series("Analog Model").Points.AddXY(chartPointX, 360 * (PhaseOffset.real + LastPhase))

                If frm.MenuItem_Data_ExportDataToExcel.Checked Then
                    LockTimeArray(i, 0) = chartPointX
                    LockTimeArray(i, 1) = chartPointY
                    LockTimeArray(i, 2) = (F + Envelope) * 0.000001 * ltparameters.ScalingFactor
                    LockTimeArray(i, 3) = (F + Envelope) * 0.000001 * ltparameters.ScalingFactor
                    LockTimeArray(i, 4) = 360 * PhaseOffset.real
                End If

                '   Update Peak times and lock times
                If ltparameters.PositiveSwitch And (chartPointY * 1000000.0 > ltparameters.Freq_PeakFreq) Then
                    ltparameters.Freq_PeakTime = ltparameters.StartTime + t
                    ltparameters.Freq_PeakFreq = chartPointY * 1000000.0
                End If

                If Not (ltparameters.PositiveSwitch) And (chartPointY * 1000000.0 < ltparameters.Freq_PeakFreq) Then
                    ltparameters.Freq_PeakTime = ltparameters.StartTime + t
                    ltparameters.Freq_PeakFreq = chartPointY * 1000000.0
                End If

                If Math.Abs(PhaseOffset.real) > Math.Abs(ltparameters.Phase_PeakPhase) Then
                    ltparameters.Phase_PeakPhase = Math.Abs(PhaseOffset.real)
                    ltparameters.Phase_PeakTime = t + ltparameters.StartTime
                End If

                If PhaseOffset.real > ltparameters.PhaseYaxisMax Then
                    ltparameters.PhaseYaxisMax = PhaseOffset.real
                End If
                If PhaseOffset.real < ltparameters.PhaseYaxisMin Then
                    ltparameters.PhaseYaxisMin = PhaseOffset.real
                End If


            End If
        Next i

        '   Determine Lock Time
        ltparameters.Freq_TotalLockTime = ltparameters.StartTime + ltparameters.Freq_LockTime
        ltparameters.Phase_TotalLockTime = ltparameters.StartTime + ltparameters.Phase_LockTime

        If frm.MenuItem_Data_ExportDataToExcel.Checked Then
            LockTimeSheet.Range("A" + CStr(ltparameters.StartRow)).Resize(ltparameters.NumPoints - ltparameters.DisplayStartPoint, 5).Value = LockTimeArray
        End If

        '   Setup if it gets called again (i.e. if fastlock then normal lock)

        ltparameters.StartRow = ltparameters.StartRow + i
        ltparameters.DisplayStartTime = t + ltparameters.DisplayStartTime
        ltparameters.DisplayStartPoint = ltparameters.DisplayStartPoint + i
        ltparameters.StartTime = t + ltparameters.StartTime
        ltparameters.Fstart = (LastFrequency + ltparameters.FastlockGlitch) / ltparameters.ScalingFactor
        ltparameters.PhaseDisturbance = 0

    End Sub

    Sub GraphLockTime_Discrete(ByRef frm As TIPLLatinumForm, ByRef ltparameters As LockTimeParameters, ByRef Filter_NoFastlock As LoopFilter, Filter_Fastlock As LoopFilter, ByRef LockTimeSheet As Object)

        Dim RdivPhase As Double, Row As Long
        Dim dt As Double, t As Double, dtN As Double, dtR As Double
        Dim dt_Old As Double, t_old As Double, RdivPhase_old
        Dim CPS As Integer, CPout As Double
        Dim dt_MinOnTime As Double, CPout_MinONTime As Double

        Dim TestLTparameters As LockTimeParameters
        Dim ChartPointX, ChartPointY As Double, ChartPointY2 As Double
        Dim QuitTimer As Long, bCancel As Boolean, MaxTimeout As Long
        Dim OldLTParameters As LockTimeParameters, tPrint As Double, dtPrint As Double

        Dim LockTimeArray(5000, 8) As Double, ArrayRow As Long, MaxArrayRow As Long, ArrayPasteRow As Long
        Dim Epsilon As Double, TotalCycleSlips As Long, CycleSlips As Long, tCycleSlip As Double

        Dim FastLockOn As Boolean, Filter As LoopFilter, Kpd As Double

        If (ltparameters.Range < 0) Then Exit Sub

        Epsilon = 0.000000000000001  ' 1 fs

        If ltparameters.DiscreteLT_MinOnTime < 2 * Epsilon Then ltparameters.DiscreteLT_MinOnTime = 2 * Epsilon

        If (Math.Abs(ltparameters.Fstart - ltparameters.Fstop) < Epsilon) And (Math.Abs(ltparameters.PhaseDisturbance) < Epsilon) Then Exit Sub

        If ("Infinite Bandwidth" = Filter_NoFastlock.Type) Then
            frm.txtbox_LT_Frequency_LockTime_Discrete.Text = 0
            frm.txtbox_LT_Frequency_TotalLockTime_Discrete.Text = ((ltparameters.StartTime) * 1000000.0#).ToString("####.#")
            frm.txtbox_LT_Frequency_PeakFrequency_Discrete.Text = ((ltparameters.Fstart) * 0.000001#).ToString("####.#####")
            frm.txtbox_LT_Frequency_PeakTime_Discrete.Text = ((ltparameters.StartTime) * 1000000.0#).ToString("#####.#")

            '   Initialize Starting Point
            For i = 0 To ltparameters.NumPoints - 1
                t = ltparameters.DisplayStartTime - ltparameters.StartTime + i * ltparameters.TimeStep

                'Plot Discrete Freq
                ChartPointX = (t + ltparameters.StartTime) * 1000000.0#
                ChartPointY = (ltparameters.Fstop) * 0.000001 * ltparameters.ScalingFactor
                frm.chart_LT_Primary.Series("Discrete Model").Points.AddXY(ChartPointX, ChartPointY)
                If frm.MenuItem_Data_ExportDataToExcel.Checked Then
                    LockTimeArray(i, 0) = ChartPointX
                    LockTimeArray(i, 1) = ChartPointY
                End If
            Next i

            Exit Sub
        End If

        '   Expand array if ShowAllPoints
        QuitTimer = TimeOfDay.Second + 60 * TimeOfDay.Minute + 3600 * TimeOfDay.Hour
        MaxTimeout = CLng(frm.txtbox_Diagram_MaxCalcTime.Text)
        bCancel = False
        tPrint = ltparameters.DisplayStartTime - ltparameters.StartTime
        dtPrint = ltparameters.TimeStep


        '   -----------------------------------------------------------------------------------------------------------
        '   Step 0:  Initialize

        '   While t < range+epsilon
        '       Step 1:     Calculate time to next R, dtR
        '       Step 2:     Calculate time to next N, dtN
        '       Step 3:     Calculate time to next charge pump action, dt
        '       Step 4:     Display Results
        '       Step 5:     Check Metrics (Lock Time to Frequency/Phase, Peak Frequency/Phase)
        '       Step 6:     UpdateDiscreteLTParameters & RdivPhase
        '       Step 7:     Update Charge Pump Gain and VCO Gain with NonIdeal Modeling
        '       Step 8:     Determine New Charge Pump State,Charge Pump Gain, and zero out round-off errors for R & N divider phase
        '       Step 9:     Check for cycle slips
        '       Step 10:     t = t + dt
        '       Step 11:    Disengage Fastlock if needed
        '       Step 12:    Exit out of loop if time limit expired   
        '   -----------------------------------------------------------------------------------------------------------

        '   Step 0:  Initialize
        '   -------------------
        ltparameters.Freq_LockTime = 0
        ltparameters.Phase_LockTime = 0
        frm.txtbox_Status_Simulation.Text = "Calculating Disctete Lock Time Model ... 0%"
        frm.txtbox_Status_Simulation.Update()


        ltparameters.VCOPhase = 0
        ltparameters.NdivPhase = 0
        ltparameters.PhaseYaxisMin2 = 10000000000.0
        ltparameters.PhaseYaxisMax2 = -10000000000.0

        '   Set up Time Step
        ltparameters.V1 = 0
        ltparameters.V2 = 0
        ltparameters.V3 = 0
        ltparameters.V4 = 0
        ltparameters.Fvco = ltparameters.Fstart

        If ltparameters.FastlockTimeOut > Epsilon Then
            Filter = Filter_Fastlock
            FastLockOn = True
        Else
            Filter = Filter_NoFastlock
            FastLockOn = False
        End If

        CPS = 0
        CPout = -ltparameters.DiscreteLT_TriState
        Kpd = Filter.Kpd
        t = 0
        dtR = 0
        dtN = 0
        dt = 1
        TotalCycleSlips = 0
        tCycleSlip = -1
        If ltparameters.PhaseDisturbance < 0 Then
            dtR = -ltparameters.PhaseDisturbance / 360.0 / Filter.Fpd
        Else
            dtN = ltparameters.PhaseDisturbance / 360.0 / Filter.Fpd
        End If

        Row = 1
        ArrayRow = 1
        MaxArrayRow = 5000
        ArrayPasteRow = ltparameters.StartRow


        '   Record First Point
        frm.chart_LT_Primary.Series("Discrete Model").Points.AddXY(ltparameters.DisplayStartTime * 1000000.0#, ltparameters.ScalingFactor / 1000000.0# * ltparameters.Fvco)
        frm.chart_LT_Secondary.Series("Discrete Model").Points.AddXY(ltparameters.DisplayStartTime * 1000000.0#, ltparameters.VCOPhase * 360)
        frm.chart_LT_Secondary.Series("CP On Time").Points.AddXY(0, 0)

        If frm.MenuItem_Data_ExportDataToExcel.Checked Then
            LockTimeArray(0, 0) = ltparameters.DisplayStartTime * 1000000.0#
            LockTimeArray(0, 1) = ltparameters.ScalingFactor / 1000000.0# * ltparameters.Fvco
            LockTimeArray(0, 2) = 360 * ltparameters.VCOPhase
            LockTimeArray(0, 3) = (1000000000.0 / Filter.Fpd) * (1.0 - RdivPhase)
            LockTimeArray(0, 4) = (1000000000.0 * Filter.N / ltparameters.Fvco) * (1.0 - ltparameters.NdivPhase)
            LockTimeArray(0, 5) = 0
            LockTimeArray(0, 6) = 0
            LockTimeArray(0, 7) = 0
            LockTimeArray(0, 8) = 0
        End If

        tPrint = dtPrint

        While (t < ltparameters.Range + Epsilon) And (False = bCancel)

            OldLTParameters = ltparameters

            RdivPhase_old = RdivPhase
            dt_Old = dt

            '       Step 1:     Calculate time to next R, dtR
            '       ------------------------------------------
            dtR = (1 - RdivPhase) / Filter.Fpd

            '       Step 2:     Calculate time to next N, dtN
            '       ------------------------------------------
            If ltparameters.NdivPhase > 1 Then
                ltparameters.NdivPhase = ltparameters.NdivPhase - Math.Floor(ltparameters.NdivPhase)
            ElseIf ltparameters.NdivPhase < -1 Then
                ltparameters.NdivPhase = ltparameters.NdivPhase - Math.Floor(ltparameters.NdivPhase)
            End If

            '   Calculate time to next N cycle
            If ltparameters.NdivPhase < Epsilon Then
                dtN = ltparameters.NdivPhase * Filter.N / ltparameters.Fvco
            Else
                dtN = (1 - ltparameters.NdivPhase) * Filter.N / ltparameters.Fvco
            End If

            '   Based on this Estimate, Create a more Accurate Estimate
            TestLTparameters = ltparameters
            Call UpdateDiscreteLTParameters(dtN, CPout, Filter.Kvco, Filter, TestLTparameters)
            dtN = dtN + (1 - TestLTparameters.NdivPhase) * Filter.N / TestLTparameters.Fvco

            If TimeOfDay.Second + 60 * TimeOfDay.Minute + 3600 * TimeOfDay.Hour - QuitTimer > MaxTimeout Then
                bCancel = True
                Exit While
            End If

            '   Do a more accurate 2nd estimate
            TestLTparameters = ltparameters
            Call UpdateDiscreteLTParameters(dtN, CPout, Filter.Kvco, Filter, TestLTparameters)
            dtN = dtN + (1 - TestLTparameters.NdivPhase) * Filter.N / TestLTparameters.Fvco

            If TimeOfDay.Second + 60 * TimeOfDay.Minute + 3600 * TimeOfDay.Hour - QuitTimer > MaxTimeout Then
                bCancel = True
                Exit While
            End If


            '   Do a more accurate 3rd estimate
            TestLTparameters = ltparameters
            Call UpdateDiscreteLTParameters(dtN, CPout, Filter.Kvco, Filter, TestLTparameters)
            dtN = dtN + (1 - TestLTparameters.NdivPhase) * Filter.N / TestLTparameters.Fvco


            If TimeOfDay.Second + 60 * TimeOfDay.Minute + 3600 * TimeOfDay.Hour - QuitTimer > MaxTimeout Then
                bCancel = True
                Exit While
            End If

            '       Step 3:     Calculate time to next charge pump action, dt
            '       -----------------------------------------------------------------
            '       a.  If CPS = -1, then dt =dtR
            '       b.  elseif CPS =  1, then dt=dtN
            '       c.  elseif dtN < dtR then dt=dtN
            '       d.  else dt=dtR
            '       e.  Corret for Min On Time

            If (CPS = -1) Then
                dt = dtR
            ElseIf (CPS = 1) Then
                dt = dtN
                t = Math.Round(t * Filter.Fpd) / Filter.Fpd
            ElseIf (dtN < dtR) Then
                dt = dtN
            Else
                dt = dtR
            End If

            '   Correct dt if it is below the minimum charge pump on time
            If (dt < ltparameters.DiscreteLT_MinOnTime) And (CPS <> 0) Then
                dt_MinOnTime = ltparameters.DiscreteLT_MinOnTime - dt
                dt = ltparameters.DiscreteLT_MinOnTime
            Else
                dt_MinOnTime = -1
            End If


            '       Step 4:     Display Results
            '       ---------------------------

            '   If ShowAllPoints, then just make it so this only does it for the point in question
            If frm.chkbox_LT_DiscreteModel_ShowCalculatedPoints.Checked Then tPrint = t
            If (t < Epsilon) Then
                '   Fix up with new calculated value of dt
                LockTimeArray(0, 7) = dt * 1000000000.0#
            End If

            '   Print off all the points between the last two active cycles
            While (tPrint < t + Epsilon) And (t > Epsilon)
                ChartPointX = (OldLTParameters.DisplayStartTime + tPrint) * 1000000.0#
                ChartPointY = ltparameters.ScalingFactor / 1000000.0# * (OldLTParameters.Fvco + (ltparameters.Fvco - OldLTParameters.Fvco) / (t - t_old) * (tPrint - t_old))
                ChartPointY2 = 360 * (OldLTParameters.VCOPhase + (ltparameters.VCOPhase - OldLTParameters.VCOPhase) * (tPrint - t_old) / (t - t_old))
                frm.chart_LT_Primary.Series("Discrete Model").Points.AddXY(ChartPointX, ChartPointY)


                frm.chart_LT_Secondary.Series("Discrete Model").Points.AddXY(ChartPointX, ChartPointY2)
                frm.chart_LT_Secondary.Series("CP On Time").Points.AddXY(ChartPointX, CPS * dt * 1000000000.0#)

                If frm.MenuItem_Data_ExportDataToExcel.Checked Then

                    LockTimeArray(ArrayRow, 0) = ChartPointX
                    LockTimeArray(ArrayRow, 1) = ChartPointY
                    LockTimeArray(ArrayRow, 2) = ChartPointY2
                    LockTimeArray(ArrayRow, 3) = dtR * 1000000000.0
                    LockTimeArray(ArrayRow, 4) = dtN * 1000000000.0
                    LockTimeArray(ArrayRow, 5) = CPS * dt * 1000000000.0#
                    LockTimeArray(ArrayRow, 6) = CPS
                    LockTimeArray(ArrayRow, 7) = dt * 1000000000.0#
                    LockTimeArray(ArrayRow, 8) = TotalCycleSlips

                    ArrayRow = ArrayRow + 1

                    If (ArrayRow = MaxArrayRow) Then
                        LockTimeSheet.Range("I" + CStr(ArrayPasteRow)).Resize(MaxArrayRow, 9).Value = LockTimeArray
                        ArrayPasteRow = ArrayPasteRow + MaxArrayRow
                        ArrayRow = 0
                    End If

                End If

                If (tPrint > ltparameters.Range - Epsilon) Then
                    tPrint = 1000000000000.0
                Else
                    tPrint = tPrint + dtPrint
                End If

                If CPS * dt * 1000000000.0# > ltparameters.PhaseYaxisMax2 Then ltparameters.PhaseYaxisMax2 = CPS * dt * 1000000000.0#
                If CPS * dt * 1000000000.0# < ltparameters.PhaseYaxisMin2 Then ltparameters.PhaseYaxisMin2 = CPS * dt * 1000000000.0#

                Row = Row + 1

                '        frm.txtbox_Status_Simulation.Text = "Calculating Disctete Lock Time Model ... " + (100 * t / ltparameters.Range).ToString("##.#") + "%"
                '       frm.txtbox_Status_Simulation.Update()
            End While



            '       Step 5:     Check Metrics (Lock Time to Frequency/Phase, Peak Frequency/Phase)
            '       ------------------------------------------------------------------------------
            If Math.Abs(ltparameters.Fvco - ltparameters.Fstop) > ltparameters.FTol Then
                ltparameters.Freq_LockTime = t
                ltparameters.Freq_TotalLockTime = t + ltparameters.StartTime
            End If

            If Math.Abs(ltparameters.VCOPhase) > ltparameters.Ptol Then
                ltparameters.Phase_LockTime = t
                ltparameters.Phase_TotalLockTime = t + ltparameters.StartTime
            End If

            If (ltparameters.Fstart < ltparameters.Fstop) And (ltparameters.Fvco > ltparameters.Freq_PeakFreq) Then
                ltparameters.Freq_PeakFreq = ltparameters.Fvco * ltparameters.ScalingFactor
                ltparameters.Freq_PeakTime = t + ltparameters.StartTime
            ElseIf (ltparameters.Fstart > ltparameters.Fstop) And (ltparameters.Fvco < ltparameters.Freq_PeakFreq) Then
                ltparameters.Freq_PeakFreq = ltparameters.Fvco
                ltparameters.Freq_PeakTime = t + ltparameters.StartTime
            End If

            If Math.Abs(ltparameters.VCOPhase) > Math.Abs(ltparameters.Phase_PeakPhase) Then
                ltparameters.Phase_PeakPhase = ltparameters.VCOPhase
                ltparameters.Phase_PeakTime = t + ltparameters.StartTime
            End If

            '   Expand Min and Max Axis if Necessary
            If ltparameters.VCOPhase > ltparameters.PhaseYaxisMax Then
                ltparameters.PhaseYaxisMax = ltparameters.VCOPhase
            End If
            If ltparameters.VCOPhase < ltparameters.PhaseYaxisMin Then
                ltparameters.PhaseYaxisMin = ltparameters.VCOPhase
            End If

            '       Step 6:     UpdateDiscreteLTParameters & RdivPhase
            '       --------------------------------------------------
            If (dt_MinOnTime > 0) Then

                '   Do first the section where charge pump is on properly
                Call UpdateDiscreteLTParameters(dt - dt_MinOnTime, CPout, Filter.Kvco, Filter, ltparameters)

                '   Now model the part where both up and down currents are on simultaneously
                If ltparameters.DiscreteLT_NonIdeal_EN Then
                    CPout_MinONTime = -ltparameters.DiscreteLT_TriState + Kpd * ltparameters.DiscreteLT_Mismatch
                    If (ltparameters.DiscreteLT_NonIdeal_CPKneeMin > 0.01) And (ltparameters.Fvco > ltparameters.DiscreteLT_NonIdeal_Fmin) Then
                        CPout_MinONTime = CPout_MinONTime + Filter.Kpd * Math.Exp((ltparameters.DiscreteLT_NonIdeal_Fmin - ltparameters.Fvco) / ltparameters.DiscreteLT_NonIdeal_CPKneeMin)
                    End If
                    If (ltparameters.DiscreteLT_NonIdeal_CPKneeMax > 0.01) And (ltparameters.Fvco < ltparameters.DiscreteLT_NonIdeal_Fmax) Then
                        CPout_MinONTime = CPout_MinONTime + Filter.Kpd * Math.Exp((ltparameters.Fvco - ltparameters.DiscreteLT_NonIdeal_Fmax) / ltparameters.DiscreteLT_NonIdeal_CPKneeMax)
                    End If
                Else
                    CPout_MinONTime = 0
                End If

                Call UpdateDiscreteLTParameters(dt_MinOnTime, CPout_MinONTime, Filter.Kvco, Filter, ltparameters)
            Else
                Call UpdateDiscreteLTParameters(dt, CPout, Filter.Kvco, Filter, ltparameters)
            End If

            RdivPhase = RdivPhase + dt * Filter.Fpd

            '       Step 7:     Update Charge Pump Gain and VCO Gain with NonIdeal Modeling
            '       -----------------------------------------------------------------------
            If ltparameters.DiscreteLT_NonIdeal_EN Then
                '   Update Kvco
                If (ltparameters.DiscreteLT_NonIdeal_KvcoMin > 0.00000001) And (ltparameters.DiscreteLT_NonIdeal_KvcoMax > 0.00000001) And (ltparameters.DiscreteLT_NonIdeal_Fmin > 0.00000001) And (ltparameters.DiscreteLT_NonIdeal_Fmax > 0.00000001) Then
                    If (ltparameters.Fvco < ltparameters.DiscreteLT_NonIdeal_Fmin) Then
                        Filter.Kvco = ltparameters.DiscreteLT_NonIdeal_KvcoMin
                    ElseIf (ltparameters.Fvco > ltparameters.DiscreteLT_NonIdeal_Fmax) Then
                        Filter.Kvco = ltparameters.DiscreteLT_NonIdeal_KvcoMax
                    Else
                        Filter.Kvco = ltparameters.DiscreteLT_NonIdeal_KvcoMin + (ltparameters.DiscreteLT_NonIdeal_KvcoMax - ltparameters.DiscreteLT_NonIdeal_KvcoMin) * (ltparameters.Fvco - ltparameters.DiscreteLT_NonIdeal_Fmin) / (ltparameters.DiscreteLT_NonIdeal_Fmax - ltparameters.DiscreteLT_NonIdeal_Fmin)
                    End If
                End If

                '   Update Kpd with Knee, Leakage, and Mismatch
                If CPS = -1 Then
                    If (ltparameters.DiscreteLT_NonIdeal_CPKneeMin < 0.01) Then
                        Kpd = Filter.Kpd
                    ElseIf (ltparameters.Fvco < ltparameters.DiscreteLT_NonIdeal_Fmin) Then
                        Kpd = 0
                    Else
                        Kpd = Filter.Kpd * (1 - Math.Exp((ltparameters.DiscreteLT_NonIdeal_Fmin - ltparameters.Fvco) / ltparameters.DiscreteLT_NonIdeal_CPKneeMin))
                    End If

                ElseIf CPS = 1 Then
                    If (ltparameters.DiscreteLT_NonIdeal_CPKneeMax < 0.01) Then
                        Kpd = Filter.Kpd
                    ElseIf (ltparameters.Fvco > ltparameters.DiscreteLT_NonIdeal_Fmax) Then
                        Kpd = 0
                    Else
                        Kpd = Filter.Kpd * (1 - Math.Exp((ltparameters.Fvco - ltparameters.DiscreteLT_NonIdeal_Fmax) / ltparameters.DiscreteLT_NonIdeal_CPKneeMax))
                    End If
                End If

            End If

            '       Step 8:     Determine New Charge Pump State,Charge Pump Current, and zero out round-off errors for R & N divider phase
            '       ----------------------------------------------------------------------------------------------------------------------
            If (CPS = -1) Then
                CPS = 0
                CPout = -ltparameters.DiscreteLT_TriState
                If (dtR < ltparameters.DiscreteLT_MinOnTime) Then
                    RdivPhase = (ltparameters.DiscreteLT_MinOnTime - dtR) * Filter.Fpd
                Else
                    RdivPhase = 0
                End If

            ElseIf (CPS = 1) Then
                CPS = 0
                CPout = -ltparameters.DiscreteLT_TriState
                If (dtN < ltparameters.DiscreteLT_MinOnTime) Then
                    ltparameters.NdivPhase = (ltparameters.DiscreteLT_MinOnTime - dtN) * (ltparameters.Fvco + OldLTParameters.Fvco) / (2 * Filter.N)
                Else
                    ltparameters.NdivPhase = 0
                End If

            ElseIf (dtN < dtR) Then
                CPS = -1
                CPout = -ltparameters.DiscreteLT_TriState - Kpd * (1 - ltparameters.DiscreteLT_Mismatch / 2)
                ltparameters.NdivPhase = 0
                '       ltparameters.VCOPhase = Math.Round(ltparameters.VCOPhase / Filter.N) * Filter.N
            Else
                CPS = 1
                CPout = -ltparameters.DiscreteLT_TriState + Kpd * (1 + ltparameters.DiscreteLT_Mismatch / 2)
                RdivPhase = 0
            End If

            '       Step 9:     Check for cycle slips
            '       ---------------------------------

            '   Check for R Divider Cycle Slips
            If (RdivPhase > 1) Then
                CycleSlips = Math.Round(RdivPhase)
                RdivPhase = RdivPhase - CycleSlips
                TotalCycleSlips = TotalCycleSlips + CycleSlips
                ltparameters.VCOPhase = ltparameters.VCOPhase + Filter.N * CycleSlips
                If (1 = TotalCycleSlips) Then tCycleSlip = t
            End If

            '   Check for N divider Cycle Slips 
            If (ltparameters.NdivPhase > 1) Then
                CycleSlips = Math.Floor(ltparameters.NdivPhase)
                ltparameters.NdivPhase = ltparameters.NdivPhase - CycleSlips
                TotalCycleSlips = TotalCycleSlips + CycleSlips
                ltparameters.VCOPhase = ltparameters.VCOPhase - Filter.N * CycleSlips
                If (1 = TotalCycleSlips) Then tCycleSlip = t
            End If

            '       Step 10:     t = t + dt
            '       ----------------------
            t_old = t
            t = t + dt

            '       Step 11:     Disengage Fastlock on the first R divider Edge that TOC Expires

            '       ----------------------
            If FastLockOn And (t > ltparameters.FastlockTimeOut) Then

                '   Disengage fastlock on TOC, but if Discrete Fastlock TOC chosen, then wait until it is on the order of the glitch or tolerance
                If (ltparameters.DiscreteLT_FastLockTimeout > -0.5) Or (Math.Abs(ltparameters.Fvco - ltparameters.Fstop) < ltparameters.FTol) Or (Math.Abs(ltparameters.Fvco - ltparameters.Fstop) < Math.Abs(ltparameters.FastlockGlitch)) Then
                    Filter = Filter_NoFastlock

                    ltparameters.DiscreteLT_FastLockTimeout = t
                    ltparameters.Fvco = ltparameters.Fvco + ltparameters.FastlockGlitch / ltparameters.ScalingFactor
                    ltparameters.VCOPhase = ltparameters.VCOPhase + 0.5 * dt * ltparameters.FastlockGlitch / ltparameters.ScalingFactor

                    If (4 = Filter.Order) Then
                        ltparameters.V4 = ltparameters.V4 + ltparameters.FastlockGlitch / ltparameters.ScalingFactor / Filter.Kvco
                    ElseIf (3 = Filter.Order) Then
                        ltparameters.V3 = ltparameters.V3 + ltparameters.FastlockGlitch / ltparameters.ScalingFactor / Filter.Kvco
                    Else
                        ltparameters.V1 = ltparameters.V1 + ltparameters.FastlockGlitch / ltparameters.ScalingFactor / Filter.Kvco
                    End If

                    Kpd = Filter.Kpd
                    FastLockOn = False
                End If

            End If

            '       Step 12:    Exit out of loop if time limit expired 
            '       --------------------------------------------------
            If TimeOfDay.Second + 60 * TimeOfDay.Minute + 3600 * TimeOfDay.Hour - QuitTimer > MaxTimeout Then
                bCancel = True
                Exit While
            End If

            frm.txtbox_Status_Simulation.Text = "Calculating ... " + (100 * t / ltparameters.Range).ToString("##.#") + "%"
            frm.txtbox_Status_Simulation.Update()

            If ltparameters.Fvco < 2 Then
                bCancel = True
            End If

        End While

        frm.txtbox_Status_Simulation.Text = "Discrete Lock Time Model Calculated."

        '   Show Cycle Slips and Charge Pump On Time
        frm.txtbox_LT_DiscreteModel_CycleSlips.Text = TotalCycleSlips
        If tCycleSlip < -0.5 Then
            frm.txtbox_LT_DiscreteModel_TimeToFirstCycleSlip.Text = "n/a"
        ElseIf tCycleSlip < 0.000001 Then
            frm.txtbox_LT_DiscreteModel_TimeToFirstCycleSlip.Text = (1000000.0 * tCycleSlip).ToString("0.##")
        Else
            frm.txtbox_LT_DiscreteModel_TimeToFirstCycleSlip.Text = (1000000.0 * tCycleSlip).ToString("####.##")
        End If


        If frm.MenuItem_Data_ExportDataToExcel.Checked Then
            LockTimeSheet.cells(4, 10) = (1000000.0# * ltparameters.Freq_LockTime).ToString("####.#")
            LockTimeSheet.cells(5, 10) = (1000000.0# * ltparameters.Phase_LockTime).ToString("####.#")
            LockTimeSheet.cells(6, 10) = (1000000.0# * (ltparameters.Freq_LockTime + ltparameters.VCOCalTime)).ToString("####.#")
            LockTimeSheet.cells(7, 10) = (1000000.0# * (ltparameters.Phase_LockTime + ltparameters.VCOCalTime)).ToString("####.#")

            LockTimeSheet.cells(10, 10) = (1000000.0# * ltparameters.Freq_PeakTime).ToString("####.#")
            LockTimeSheet.cells(11, 10) = (1000000.0# * ltparameters.Phase_PeakTime).ToString("####.#")
            LockTimeSheet.cells(12, 10) = (0.000001# * (ltparameters.Freq_PeakFreq)).ToString("####.#")
            LockTimeSheet.cells(13, 10) = (0.000001 * (ltparameters.Phase_PeakPhase) * 360).ToString("####.#")

            '   Paste the remainer of the LockTimeArray
            If (ArrayRow > 1) Then
                LockTimeSheet.Range("I" + CStr(ArrayPasteRow)).Resize(ArrayRow, 9).Value = LockTimeArray
            End If

        End If

        frm.grpbox_LT_DiscreteModel_Phase.Show()
        frm.grpbox_LT_DiscreteModel.Show()

        '   update for Next Pass
        ltparameters.Fstart = 1000000.0 * ltparameters.Fvco * ltparameters.ScalingFactor
        ltparameters.StartTime = t

        If ltparameters.DiscreteLT_FastLockTimeout < -0.5 Then ltparameters.DiscreteLT_FastLockTimeout = ltparameters.Range



        If bCancel Then frm.txtbox_Status_Simulation.Text = "Maximum calculation time exceeded.  Simulation terminated prematurely."
    End Sub


    Function UpdateDiscreteLTParameters(ByRef t As Double, ByRef CPout As Double, ByRef Kvco As Double, ByRef filter As LoopFilter, ByRef ltparameters As LockTimeParameters)
        Dim dP As Double
        Dim A0 As Double, T1 As Double, T2 As Double, T3 As Double, T4 As Double
        Dim V1 As Double, V2 As Double, V3 As Double, V4 As Double
        Dim P1 As Double, P3 As Double, Q1 As Double, Q3 As Double
        Dim R1 As Double, R3 As Double, R4 As Double, S1 As Double, S3 As Double, S4 As Double

        '   Get Old States
        ltparameters.FvcoOld = ltparameters.Fvco
        V1 = ltparameters.V1
        V2 = ltparameters.V2
        V3 = ltparameters.V3
        V4 = ltparameters.V4
        A0 = filter.A0
        T1 = filter.T1
        T2 = filter.T2
        T3 = filter.T3
        T4 = filter.T4

        '   Calculate New Voltages
        ltparameters.V2 = V2 + t * CPout / A0

        If filter.Order > 1 Then
            ltparameters.V1 = V2 + (V1 - V2) * (Math.Exp(-t / T1))
            ltparameters.V1 = ltparameters.V1 + (CPout / A0) * (t + (T2 - T1) * (1 - Math.Exp(-t / T1)))
        End If

        If filter.Order > 2 Then
            P1 = (CPout / A0) * T1 * (T1 - T2) / (T1 - T3)
            P3 = (CPout / A0) * T3 * (T3 - T2) / (T3 - T1)
            Q1 = (V1 - V2) * T1 / (T1 - T3)
            Q3 = V3 - (T1 * V1 - T3 * V2) / (T1 - T3)

            ltparameters.V3 = V2 + (CPout / A0) * (t + T2 - T1 - T3) + (P1 + Q1) * Math.Exp(-t / T1) + (P3 + Q3) * Math.Exp(-t / T3)
        End If

        If filter.Order = 4 Then
            R1 = (CPout / A0) * T1 ^ 2 * (T1 - T2) / (T1 - T3) / (T1 - T4)
            R3 = (CPout / A0) * T3 ^ 2 * (T3 - T2) / (T3 - T1) / (T3 - T4)
            R4 = (CPout / A0) * T4 ^ 2 * (T4 - T2) / (T4 - T3) / (T4 - T1)

            S1 = (V1 - V2) * T1 ^ 2 / (T1 - T3) / (T1 - T4)
            S3 = V3 - V2 + (V1 - V2) * T1 * T3 / (T3 - T1) / (T3 - T4)
            S4 = V4 - V3 - (V2 - V1) * T1 * T4 / (T4 - T3) / (T4 - T1)
            ltparameters.V4 = V2 + (CPout / A0) * (t + T2 - T1 - T3 - T4) + (R1 + S1) * Math.Exp(-t / T1) + (R3 + S3) * Math.Exp(-t / T3) + (R4 + S4) * Math.Exp(-t / T4)

        End If

        If filter.Order = 1 Then
            ltparameters.Fvco = ltparameters.Fstart + Kvco * (ltparameters.V2 + CPout * T2 / A0)
            dP = V2 * t + (t ^ 2 / 2) * CPout / A0 + CPout * T2 * t / A0
        ElseIf filter.Order = 2 Then
            ltparameters.Fvco = ltparameters.Fstart + Kvco * ltparameters.V1
            dP = t * V2 + T1 * (V1 - V2) * (1 - Math.Exp(-t / T1))
            dP = dP + (CPout / A0) * (t ^ 2 / 2 + (T2 - T1) * (t + T1 * (Math.Exp(-t / T1) - 1)))
        ElseIf filter.Order = 3 Then
            ltparameters.Fvco = ltparameters.Fstart + Kvco * ltparameters.V3

            dP = t * V2 + t * (CPout / A0) * (t / 2 + T2 - T1 - T3) + T1 * (P1 + Q1) * (1 - Math.Exp(-t / T1)) + T3 * (P3 + Q3) * (1 - Math.Exp(-t / T3))
        ElseIf filter.Order = 4 Then
            ltparameters.Fvco = ltparameters.Fstart + Kvco * ltparameters.V4
            dP = t * V2 + t * (CPout / A0) * (t / 2 + T2 - T1 - T3 - T4) + T1 * (R1 + S1) * (1 - Math.Exp(-t / T1)) + T3 * (R3 + S3) * (1 - Math.Exp(-t / T3)) + T4 * (R4 + S4) * (1 - Math.Exp(-t / T4))
        End If

        '   Calculate New Output Phase
        ltparameters.NdivPhase = ltparameters.NdivPhase + Kvco * dP / filter.N + t * ltparameters.Fstart / filter.N
        ltparameters.VCOPhase = ltparameters.VCOPhase + Kvco * dP - t * (ltparameters.Fstop - ltparameters.Fstart)

        '   Ensure that the VCO Frequency never goes below 1 Hz
        If ltparameters.Fvco < 1 Then
            ltparameters.Fvco = 1
        End If



        Return 0
    End Function



    Function CalculateLT_VCOCAL_CLK(Fosc As Double, frm As TIPLLatinumForm, LT_VCOCAL_FOSCRULE As String) As Double

        '   Function is run whenever VCO is loaded, Cal constants are changed, or Fosc is changed
        Dim CalDiv As Integer, listValues As String(), i As Integer, Buffer As String, FoscLimit As Double, Index As Integer


        '   Scan through list and find the index of the Fosc that Satisfies
        listValues = LT_VCOCAL_FOSCRULE.Split(",")
        Index = -1
        For i = 1 To listValues.Length - 1
            Buffer = listValues(i)
            If Buffer = "Else" Then
                Index = i
                Exit For
            ElseIf InStr(Buffer, "FoscLE") > 0 Then
                Buffer = Right(Buffer, Len(Buffer) - 6)
                If IsNumeric(Buffer) Then
                    FoscLimit = CDbl(Buffer) + 0.000001
                    If FoscLimit > Fosc Then
                        Index = i
                        Exit For
                    End If

                End If
            ElseIf InStr(Buffer, "FoscLT") > 0 Then
                Buffer = Right(Buffer, Len(Buffer) - 6)
                If IsNumeric(Buffer) Then
                    FoscLimit = CDbl(Buffer) - 0.000001
                    If FoscLimit > Fosc Then
                        Index = i
                        Exit For
                    End If
                End If
            End If
        Next

        '   Now choose which column
        If Index = -1 Then
            Buffer = "-1"
        ElseIf listValues(0) = "R=1" Then
            If frm.txtbox_Diagram_PLL_R.Text = "1" Then
                Buffer = listValues(Index + 2)
            Else
                Buffer = listValues(Index + 1)
            End If
        Else
            Buffer = listValues(Index + 1)
        End If

        CalDiv = CInt(Buffer)
        CalculateLT_VCOCAL_CLK = Fosc / CalDiv

    End Function

End Module