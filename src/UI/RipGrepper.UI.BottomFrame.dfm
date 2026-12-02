object RipGrepperBottomFrame: TRipGrepperBottomFrame
  Left = 0
  Top = 0
  Width = 800
  Height = 26
  Margins.Left = 8
  Margins.Top = 8
  Margins.Right = 8
  Margins.Bottom = 8
  Align = alBottom
  TabOrder = 0
  OnResize = FrameResize
  object pnlBottom: TPanel
    Left = 0
    Top = 0
    Width = 800
    Height = 26
    Margins.Left = 8
    Margins.Top = 8
    Margins.Right = 8
    Margins.Bottom = 8
    Align = alClient
    BevelOuter = bvNone
    ParentBackground = False
    ParentColor = True
    TabOrder = 0
    object StatusBar1: TStatusBar
      AlignWithMargins = True
      Left = 3
      Top = 0
      Width = 794
      Height = 23
      Margins.Top = 0
      Action = ActionStatusBar
      Align = alClient
      Panels = <
        item
          Width = 300
        end
        item
          Alignment = taCenter
          Style = psOwnerDraw
          Width = 175
        end
        item
          Alignment = taRightJustify
          Text = 'RipGrepper v1.0.0      '
          Width = 345
        end
        item
          Alignment = taCenter
          Style = psOwnerDraw
          Width = 24
        end>
      OnClick = StatusBar1Click
      OnDrawPanel = StatusBar1DrawPanel
    end
  end
  object Timer1: TTimer
    Enabled = False
    Interval = 80
    OnTimer = Timer1Timer
    Left = 310
    Top = 65531
  end
  object ActionList: TActionList
    Left = 227
    Top = 65531
    object ActionStatusBar: TAction
      OnUpdate = ActionStatusBarUpdate
    end
  end
end
