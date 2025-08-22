[General]
SyntaxVersion=2
BeginHotkey=121
BeginHotkeyMod=0
PauseHotkey=0
PauseHotkeyMod=0
StopHotkey=123
StopHotkeyMod=0
RunOnce=1
EnableWindow=
MacroID=e4ddde39-2774-4035-b02d-43f6c9119a78
Description=自动刷狗牙脚本2
Enable=1
AutoRun=0
[Repeat]
Type=0
Number=1
[SetupUI]
Type=2
QUI=
[Relative]
SetupOCXFile=
[Comment]

[Script]
Public Declare Function SetDllPathW Lib "c:\ajjl_dmcj_dll\DmReg.dll" Alias "SetDllPathW" (ByVal DllPath As String, ByVal Type As Long) As Long
Import "C:\ajjl_dmcj_dll\dmcj\bingtop.vbs"
Call dmReg()
Set dm = createobject("dm.dmsoft")
dm_ret = dm.SetDict(0, "C:\ajjl_dmcj_dll\dmzk\demo.txt")
hwndEx = Plugin.Window.Search("QQ幻想之龙飞凤舞")   
Dim winHwnds, logFileName
winHwnds = Split(hwndEx, "|")
Dim blueSliderX, blueSliderY, singleMoving, currentLevel, defaultSliderImgX
blueSliderX = 707
blueSliderY = 595
singleMoving = 5
defaultSliderImgX = 684
monsters = "蝴蝶|小黑狗|坚强的小黑狗|的"
collectionItems = "蝴蝶翅膀|小狗牙|步行鸟嘴|肉片|捕兽夹"
//找当前坐标(0: 范围内随机坐标寻路， 1: 指定节点寻路)
pathFindingFlag = 1
//技能开关 0 不使用技能 1 使用F1技能
skillKeyFlag = 0
skillKey = 112
//打怪随机坐标X,Y
Dim monsterOffset
//注意，结尾必须加上这个竖杠
monsterOffset = "小黑狗,5,37|蝴蝶,5,35|坚强的小黑狗,15,37|"
Dim fblX, fblY, simpleX, simpleY, rangeX, rangeY, pathNodeArr
fblX = 1600
fblY = 900
//单次移动步长X(像素)
simpleX = 320
//单次移动步长Y(像素)
simpleY = 240
//范围X(坐标)
rangeX = 2
//范围Y(坐标)
rangeY = 3
//小黑狗1
//pathNodeArr = Array("161,124", "199,128", "230,126", "257,142", "271,156", "238,181", "193,174", "168,154", "145,144")
//小黑狗2
pathNodeArr = Array("299,137", "312,148", "332,139", "300,117", "380,127", "370,97", "315,87", "293,55", "246,86", "263,119", "294,116")
logFileName = "c:\ajjl_dmcj_dll\dog2.ini"
hwnd = winHwnds(1)
bind_ret = dm.BindWindow(Clng(hwnd), "dx2", "dx.mouse.position.lock.api|dx.mouse.cursor|dx.mouse.raw.input", "dx.keypad.input.lock.api", 101)
Call autoStart()
dm_ret = dm.UnBindWindow()
Sub autoStart()
    //创建截图文件夹
    Call createFsoPath()
    // 前置校验
    Call fontCheck()
    Dim i
    i=0
    Do While true
        // 校验当前等级 如果等于9级就停止挂机
        Call checkLevel()
        Dim moveToX, moveToY
        moveToX = CInt(Split(pathNodeArr(i), ",")(0))
        moveToY = CInt(Split(pathNodeArr(i), ",")(1))
        If i = UBound(pathNodeArr) Then 
            i = 0
        Else 
            i=i+1
        End If
        //移动到当前节点
        Do While true
        	Call collectItem()
        	Call printToFile("autoStart", "前往节点" & moveToX & "," & moveToY)
            Dim attactFlag, isInNode, attactEndFlag
            isInNode = moveToNode(moveToX, moveToY)
            Do While true
            	Call collectItem()
                attactFlag = findAndAttackMonster()
                If attactFlag = 1 Then 
                    attactEndFlag = attackMonsterEnd()
                    If attactEndFlag = 0 Then 
                        //Call collectItem()
                        Exit Do
                    End If
                End If
                If attactFlag = 0 Then 
                	Call printToFile("autoStart", "没有找到怪物,继续前往节点")
                    //Call collectItem()
                    Exit Do
                End If
                //Call collectItem()
            Loop
            If attactFlag = 0 and isInNode = 1 Then 
                Exit Do
            End If
        Loop
    Loop	
End Sub
Sub dmReg()
    //大漠注册
    PutAttachment "c:\ajjl_dmcj_dll","*.*"
    RD = SetDllPathW("c:\ajjl_dmcj_dll\dm.dll", 0) : TracePrint RD
    set dm = CreateObject("dm.dmsoft")
    dm_ret = dm.Reg("jv965720b239b8396b1b7df8b768c919e86e10f","j43r9cjujm645pa7")
    If dm_ret = 1 Then 
    	Call printToFile("dmReg", "大漠插件连接服务器注册VIP成功")
    Else 
        Call printToFile("dmReg", "大漠注册VIP失败了.返回值是:" & dm_ret)
        endscript
    End If
    dm.SetPath "c:\ajjl_dmcj_dll"
    dm_ret = dm.SetDict(0, "C:\ajjl_dmcj_dll\dmzk\QQFO.txt")
    Delay 150
End Sub
Function getCurrentIndex()
    Do While true
        s = dm.Ocr(1490, 30, 1535, 60, "ffffff-000000", 1.0)
        If s <> "" Then 
            Dim currentX, currentY, currentIndexArr
            currentIndexArr = split(s, "/")
            currentX = CInt(currentIndexArr(0))
            currentY = CInt(currentIndexArr(1))
            getCurrentIndex = currentIndexArr
            Exit Do
        End If
        Call printToFile("getCurrentIndex", "没有检测到当前所在坐标,1s后重试")
        Delay 500	
    Loop
End Function
//最小值和最大值之间获取随机数
Function zmRnd(min_val, max_val)
    Randomize
    zmRnd = Int((max_val - min_val + 1) * Rnd() + min_val)
End Function
//自动找怪
Function findMonster(fblX1, fblY1, fblX2, fblY2)
    Dim monstersArr
    dm_ret = dm.FindStrFastExS(fblX1, fblY1, fblX2, fblY2, monsters, "fd5b14-000000|ecd721-000000|4dc50b-000000|bdb3b3-000000", 0.9)
    If dm_ret <> "" Then 
        monstersArr = Split(dm_ret, "|")
        For Each value In monstersArr
            Dim monsterArr, monsterName, monsterX, monsterY, nameOffsetLen
            monsterArr = Split(value, ",")
            monsterName = monsterArr(0)
            monsterX = monsterArr(1)
            monsterY = monsterArr(2)
            nameOffsetLen = Len(monsterName) - 3
            // 血条扫描基准为3个长度 ，超过3个长度，血条的X扫描坐标要缩小
            bloodFlg = dm.FindMultiColor(monsterX - 33 - 11 + (nameOffsetLen*11), monsterY - 16, monsterX + 66 + 11 - (nameOffsetLen*11), monsterY - 4, "119922|ff7744|ffcc66|ee5522", "0|1|22cc33|ff9977|ffdd88|ff8855,0|2|55ff88|dd3300|ffaa22|ffbb99,0|3|11aa22|bb2200|ee9922|bb2200", 1.0, 1, monsterBloodX, monsterBloodY)
            If bloodFlg = 1 Then 
            	Call printToFile("findMonster", "找到怪物" & monsterName & "坐标:" & monsterX & "," & monsterY)
                findMonster = value
                Exit Function
            Else 
            	Call printToFile("findMonster", "没有找到怪物血条,下一个怪物")
            End If
        Next
        findMonster = "fail"
    Else
        findMonster = "fail"
    End If
End Function
//找到怪物并攻击
Function findAndAttackMonster()
    //范围内找怪，找怪4次，由近到远
    monsterDetail = findMonster(fblX/2 - 100,fblY/2 - 70,fblX/2 + 100,fblY/2 + 60)
    If monsterDetail <> "fail" Then 
        Call attackMonster(monsterDetail)
        findAndAttackMonster = 1
        Exit Function
    Else 
        monsterDetail = findMonster(fblX/2 - 200,fblY/2 - 140,fblX/2 + 200,fblY/2 + 120)
        If monsterDetail <> "fail" Then 
            Call attackMonster(monsterDetail)
            findAndAttackMonster = 1
            Exit Function
        Else 
            monsterDetail = findMonster(fblX/2 - 300,fblY/2 - 210,fblX/2 + 300,fblY/2 + 180)
            If monsterDetail <> "fail" Then 
                Call attackMonster(monsterDetail)
                findAndAttackMonster = 1
                Exit Function
            Else 
                monsterDetail = findMonster(blX/2 - 400,fblY/2 - 280,fblX/2 + 400,fblY/2 + 220)
                If monsterDetail <> "fail" Then 
                    Call attackMonster(monsterDetail)
                    findAndAttackMonster = 1
                    Exit Function
                End If
            End If
        End If
    End If
    Delay 50
    Call printToFile("findAndAttackMonster", "没有找到怪物")
    findAndAttackMonster = 0
End Function
//是否正在移动
Function isRunning()
    Dim lastIndex, num
    lastIndex = getCurrentIndex()
    num = 1
    Do While true
        Delay 120
        Dim currentIndex
        currentIndex = getCurrentIndex()
        If lastIndex(0) = currentIndex(0) and lastIndex(1) = currentIndex(1) Then 
            If num = 3 Then 
                isRunning = 0
                Exit Do
            End If
            num = num + 1
        Else 
            num = 1
        End If
        lastIndex = currentIndex
    Loop
    Call printToFile("isRunning", "当前已停止移动")
    Delay 100
    Call autoVerif()
    isRunning = 0
End Function
//攻击怪物
Sub attackMonster(monsterDetail)
    Dim monsterArr, monsterName, monsterX, monsterY
    //分割怪物信息
    monsterArr = Split(monsterDetail, ",")
    monsterName = monsterArr(0)
    monsterX = monsterArr(1)
    monsterY = monsterArr(2)
    //获取怪物选中偏量值
    Dim offsetStr, splitIndex, nameIndex, offsetX, offsetY, offsetArr
    nameIndex = Instr(1, monsterOffset, monsterName, 1)
    splitIndex = Instr(nameIndex, monsterOffset, "|", 1)
    offsetStr = Left(monsterOffset, splitIndex - 1)
    offsetStr = Right(offsetStr, Len(offsetStr) - nameIndex + 1)
    offsetArr = Split(offsetStr, ",")
    offsetX = offsetArr(1)
    offsetY = offsetArr(2)
    monsterX = CInt(monsterX) + CInt(offsetX) + zmRnd(1, 3)
    monsterY = CInt(monsterY) + CInt(offsetY) + zmRnd(1, 3)
    Call printToFile("attackMonster", "攻击" & monsterName & ",坐标:" & monsterX & "," & monsterY)
    //移动鼠标并打怪
    dm.MoveTo monsterX, monsterY
    Delay 100 + zmRnd(10, 30)
    dm.LeftClick 
    Delay 100
End Sub
Function attackMonsterEnd()
    //根据血条判断是否开始打怪
    Call isRunning()
    dm_ret = dm.FindStr(95, 105, 200, 130, monsters,"fd5b14-000000|ecd721-000000|4dc50b-000000|bdb3b3-000000",0.9 ,checkMonsterX,checkMonsterY)
    If checkMonsterX > 0 and checkMonsterY > 0 Then 
        Call printToFile("attackMonsterEnd", "找到到怪物状态栏")
        Dim hpIndexX, hpIndexY
        hpIndexX = 194
        hpIndexY = 133
        If skillKeyFlag = 1 Then 
            dm.KeyDown skillKey
            Delay zmRnd(20, 50)
            dm.KeyUp skillKey
            Delay 1000
        End If
        dm_ret = dm.FindColor(95, 130, 195, 140, "249d05-000000|23a600-000000|79be67-000000|b4f2a4-000000|2ed800-000000|26ae02-000000|fee5b7-000000|fab232-000000|ef9b2a-000000|fcbda6-000000|e73d06-000000|c62b05-000000|ca3307-000000|ce2e04-000000|b82303-000000", 1.0, 2, nowHpX, nowHpY)
        If nowHpX > 0 and nowHpY > 0 Then 
            currentHpScanNum = 1
            Do While true
                Call checkStatus()
                Call autoVerif()
                dm_ret = dm.FindColor(95, 130, 195, 140, "249d05-000000|23a600-000000|79be67-000000|b4f2a4-000000|2ed800-000000|26ae02-000000|fee5b7-000000|fab232-000000|ef9b2a-000000|fcbda6-000000|e73d06-000000|c62b05-000000|ca3307-000000|ce2e04-000000|b82303-000000", 1.0, 2, nowHpX, nowHpY)
                If nowHpX < 0 and nowHpY < 0 Then 
                    Call printToFile("attackMonsterEnd", "怪物已被击杀")
                    attackMonsterEnd = 2
                    Exit Function
                End If
                If hpIndexX > nowHpX Then 
                    hpIndexX = nowHpX
                    currentHpScanNum = 1
                Else 
                    currentHpScanNum = currentHpScanNum + 1
                    If currentHpScanNum = 4 Then 
                        Call printToFile("attackMonsterEnd", "血量无变化可能是，卡怪了，重新找怪")
                        attackMonsterEnd = 0
                        Exit Function
                    End If
                End If
                Delay 800
            Loop
        Else 
            attackMonsterEnd = 2
            Exit Function
        End If
    Else 
        attackMonsterEnd = 1
    End If
End Function
Sub collectItem()
    Dim itemScanNum, totalScanNum
    itemScanNum = 1
    totalScanNum = 1
    Do While true
        Delay 50
        dm_ret = dm.FindStr(0, 0, fblX, fblY, collectionItems, "f6f1ba-000000", 0.9, itemX, itemY)
        If itemX > 0 and itemY > 0 Then 
            //重置扫描次数
            itemScanNum = 1
            dm.MoveTo itemX + zmRnd(10, 20), itemY + zmRnd(18, 25)
            Delay 30 + zmRnd(10, 20)
            dm.LeftClick 
            Call isRunning()
        Else 
            //连续3次没有检测到物品，说明没有东西要捡取
            If itemScanNum > 3 Then 
                Call printToFile("collectItem", "没有需要拾取的掉落物")
                Exit Sub
            End If
            itemScanNum = itemScanNum + 1
        End If
        totalScanNum = totalScanNum + 1
        //连续6次没有检测到物品,放弃拾取
        If totalScanNum > 6 Then 
            Call printToFile("collectItem", "拾取失败")
            Exit Sub
        End If
    Loop
End Sub
//前往某个节点坐标
Function moveToNode(nodeX, nodeY)
    //获取当前坐标
    Dim currentIndex, currentX, currentY, currentRangeX, currentRangeY, targetX, targetY
    currentIndex = getCurrentIndex()
    currentX = CInt(currentIndex(0))
    currentY = CInt(currentIndex(1))
    //计算X坐标差值
    currentRangeX = nodeX - currentX
    //计算Y坐标差值
    currentRangeY = nodeY - currentY
    If Abs(currentRangeX) <= rangeX and Abs(currentRangeY) <= rangeY Then 
        Call printToFile("moveToNode", "已在当前节点范围内,前往下一个节点")
        moveToNode = 1
        Exit Function
    End If
    //计算移动像素
    targetX = calculateTargetIndex(fblX, currentRangeX, simpleX)
    targetY = calculateTargetIndex(fblY, currentRangeY, simpleY)
    dm.MoveTo targetX, targetY 
    Delay 50 + zmRnd(10, 30)
    dm.LeftClick 
    //等待移动结束
    Call isRunning()
    moveToNode = 0
End Function
Function calculateTargetIndex(fbl, targetIndex, simplePx)
    // 1 坐标 约等于 40像素
    Dim targetPx
    targetPx = targetIndex * 40
    If Abs(targetPx) > simplePx and targetPx > 0 Then 
        calculateTargetIndex = fbl/2 + (simplePx + zmRnd(-5, 5))
    ElseIf Abs(targetPx) > simplePx and targetPx < 0 Then
        calculateTargetIndex = fbl/2 - (simplePx + zmRnd(-5, 5))
    ElseIf Abs(targetPx) <= simplePx Then
        calculateTargetIndex = fbl/2 + (targetPx + zmRnd(-5, 5))
    End If
End Function
Sub checkStatus()
    dm_ret = dm.FindColor(77, 26, 176, 34, "fcbda6-000000|e73d06-000000|c62b05-000000|fee5b7-000000", 1.0, 2, nowHpX, nowHpY)
    If nowHpX > 0 and nowHpY > 0 Then 
        Call printToFile("checkStatus", "状态不佳，吃药回复")
        dm.KeyDown 113
        Delay zmRnd(30, 80)
        dm.KeyUp 113
    End If
End Sub
//过滑块验证码
Sub dmMouseSlider(move_x, move_y, target_x, singleMoving)
    Dim currentMoving
    Dim moveToX, moveToY
    moveToX = move_x + zmRnd(3, 8)
    moveToY = move_y + zmRnd(- 15 , 15)
    currentMoving = moveToX + 20
    dm.MoveTo moveToX, moveToY
    dm.LeftDown
    Delay zmRnd(30, 50)
    Do While currentMoving < target_x
        If currentMoving + singleMoving > target_x Then 
            currentMoving = target_x
        Else 
            currentMoving = currentMoving + singleMoving + zmRnd(1, 3)
        End If
        Call printToFile("dmMouseSlider", "当前移动坐标:" & currentMoving & ",目标坐标:" & target_x)
        dm.MoveTo currentMoving, move_y + zmRnd(-5 , 5)
        Delay zmRnd(80, 150)
    Loop  
    dm.LeftUp 
    Delay zmRnd(500, 800)
End Sub
Sub createFsoPath()
    //创建验证码目录
    Dim fso
    Set fso = CreateObject("Scripting.FileSystemObject")
    If (fso.FolderExists("C:\ajjl_dmcj_dll\fo_tk\hk_yzm")) Then 
        //存在删除原本的目录
        fso.DeleteFolder("C:\ajjl_dmcj_dll\fo_tk\hk_yzm")
    End If
    //创建窗口图片目录
    fso.CreateFolder ("C:\ajjl_dmcj_dll\fo_tk\hk_yzm")
End Sub
Sub autoVerif()
    Dim filePath
    filePath = "C:\ajjl_dmcj_dll\fo_tk\hk_yzm\" & Replace(Replace(Replace(Now, "/", ""), ":", ""), " ", "") & ".png"
    Do While true
        Delay 50
        dm_ret = dm.FindMultiColor(0,0,1600,768,"662222","0|1|997733,0|2|aa8844,0|3|442211",1.0,1,verificationX,verificationY)
        If verificationX > 0 and verificationY > 0 Then 
            Call printToFile("autoVerif", "找到验证码框,开始识别验证码:")
            dm_ret = dm.UnBindWindow()
            dm_ret = dm.BindWindowEx(hwnd, "gdi", "windows3", "windows", "", 0)
            Call printToFile("autoVerif", "窗口绑定完毕")
            For 2000
                dm_ret = dm.FindStr(0, 0, fblX, fblY, "安全验证", "b1f2ff-303030|e6f2ff-303030|ffe5ff-000000", 0.9, saveVerificationX, saveVerificationY)
                If saveVerificationX > 0 and saveVerificationY > 0 Then 
                    dm_ret = dm.Capture(685, 352, 968, 570, filePath)
                    Dim vercode, vercodeArr, targetX
                    Call printToFile("autoVerif", "截图完毕,开始发送验证码")
                    vercode = PostBintop("a625029939", "tangxl123", "1326", filePath)
                    Call printToFile("autoVerif", "接收到验证码识别坐标:" & vercode)
                    vercodeArr = Split(Vercode,",")
                    targetX = CInt(vercodeArr(0)) + defaultSliderImgX +5
                    Call dmMouseSlider(blueSliderX, blueSliderY, targetX, singleMoving)
                    Delay 500
                    Exit For 
                End If
                Delay 50
            Next
            dm_ret = dm.UnBindWindow()
            bind_ret = dm.BindWindow(Clng(hwnd), "dx2", "dx.mouse.position.lock.api|dx.mouse.cursor|dx.mouse.raw.input", "dx.keypad.input.lock.api", 101)
        Else 
            Exit Do
        End If
    Loop
End Sub
Sub checkLevel()
    level = dm.Ocr(0, 41, 15, 58, "f9cb2b-000000", 1.0)
    Call printToFile("checkLevel", "当前等级:" & level)
    If level = "9" Then 
        dm_ret = dm.FindMulColor(1200, fblY - 8, fblX, fblY -2, "116633-000000",1.0)
        If dm_ret = 1 Then 
            MsgBox "等级已满足，停止挂机"
            ExitScript	
        End If
    End If
    If currentLevel < level Then 
        //等级提升，开始加点
        Call dmPutDoubleKey(18, 67)
        For 3
            dm.MoveTo 656 + zmRnd(3, 8), 389 + zmRnd(3, 8)
            Delay 80 + zmRnd(10, 30)
            dm.LeftClick 
            Delay 200 + zmRnd(10, 30)
        Next
        dm.MoveTo 725 + zmRnd(3, 30), 464 + zmRnd(3, 8)
        Delay 250 + zmRnd(10, 30)
        dm.LeftClick 
        Delay 250 + zmRnd(10, 30)
        Call dmPutDoubleKey(18, 67)
    End If
    currentLevel = level
End Sub
Sub fontCheck()
    //校验是否显示怪物名称
    Call dmPutDoubleKey(18, 79)
    dm.MoveTo 764 + zmRnd(10, 30), 451 + zmRnd(3, 7)
    Delay 20 + zmRnd(10, 30)
    dm.LeftClick 
    Delay 20 + zmRnd(10, 30)
    dm_ret = dm.FindStrFastS(0, 0, fblX, fblY, "总是显示怪物名","bbaaaa-202020|998888-202020|ccbbbb-202020",1.0,intX,intY)
    If intX < 0 and intY < 0 Then
        dm.MoveTo 598 + zmRnd(1, 10), 243 + zmRnd(1, 7)
        Delay 20 + zmRnd(10, 30)
        dm.LeftClick 
        dm.MoveTo 593 + zmRnd(1, 30), 636 + zmRnd(1, 10)
        Delay 20 + zmRnd(10, 30)
        dm.LeftClick 
    Else 
        dm.MoveTo 720 + zmRnd(1, 30), 636 + zmRnd(1, 10)
        Delay 20 + zmRnd(10, 30)
        dm.LeftClick 
    End If
    Call printToFile("fontCheck", "已打开怪物名称显示")
    Delay 1000
    //校验是否显示怪物血条
    bloodFlg4 = dm.FindMulColor(750, 310, 850, 325, "119922|22cc33|55ff88|11aa22", 1.0)
    If bloodFlg4 = 1 Then 
        Exit Sub
    Else 
        bloodFlg1 = dm.FindMulColor(750, 310, 850, 325, "ff7744|ff9977|dd3300|bb2200", 1.0)
        If bloodFlg1 = 1 Then 
            Exit Sub
        Else 
            bloodFlg2 = dm.FindMulColor(750, 310, 850, 325, "ffcc66|ffdd88|ffaa22|ee9922", 1.0)
            If bloodFlg2 = 1 Then 
                Exit Sub
            Else 
                bloodFlg3 = dm.FindMulColor(750, 310, 850, 325, "ee5522|ff8855|ffbb99|bb2200", 1.0)
                If bloodFlg3 = 1 Then 
                    Exit Sub
                End If
            End If
        End If
    End If
    Call dmPutKey(45)
    Call printToFile("fontCheck", "怪物血条已显示")
End Sub
//同时按下两个按键
Sub dmPutDoubleKey(key_code1, key_code2)
    dm.KeyDown key_code1
    Delay zmRnd(30, 50)
    dm.KeyDown key_code2
    Delay zmRnd(30, 50)
    dm.KeyUp key_code1
    Delay zmRnd(30, 50)
    dm.KeyUp key_code2
    Delay zmRnd(50, 100)	
End Sub
//大漠插件按下按键
Sub dmPutKey(key_code)
    dm.KeyDown key_code
    Delay zmRnd(30, 80)
    dm.KeyUp key_code
    Delay zmRnd(300, 500)	
End Sub
//记录日志
Sub printToFile(key, value)
	dm.WriteIni "dog2-"&hwnd, dm.GetNetTime() & "-----" & key, value, logFileName
End Sub