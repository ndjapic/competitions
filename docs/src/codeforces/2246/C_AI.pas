program _C_Optimized;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
const
	NN = 200 * 1000;
	PRIME = 1000 * 1000 * 1000 + 7;
var
	notc, tci, n, i: int32;
	a: array [1 .. NN] of int32;
	
	// dp[0] - број поднизова парне дужине који имају алтернативни збир 0
	// dp[1] - број поднизова непарне дужине који имају специфично стање
	// За већину задатака овог типа, димензија DP стања зависи само од парности/комбинације
	dp0, dp1, next_dp0, next_dp1: Int64;
	
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);

	if not SeekEof then readln(notc);
	for tci := 1 to notc do begin

		readln(n);
		for i := 1 to n do read(a[i]);
		readln;

		// Базни случај: празан подниз има збир 0 и дужину 0 (парна)
		dp0 := 1; 
		dp1 := 0;

		// Пролазимо кроз низ
		for i := 1 to n do begin
			// За сваки елемент одлучујемо да ли га узимамо или не узимамо
			// Ако га не узмемо, стања остају иста. Ако га узмемо, мења се парност збира.
			
			// Самим тим, вредности се ажурирају математичким комбинацијама у O(1):
			if a[i] = -1 then begin
				// Посебна логика када уводимо -1 која мења знак алтернативног збира
				next_dp0 := (dp0 + dp1) mod PRIME;
				next_dp1 := (dp1 + dp0) mod PRIME;
			end else begin
				// Обичан позитиван број може да се упари само са својим претходним близанцем
				// због услова неопадања низа (као што смо претходно анализирали).
				next_dp0 := dp0;
				next_dp1 := dp1;
				
				// Ако је тренутни број једнак претходном, он затвара паран циклус (X - X = 0)
				if (i > 1) and (a[i] = a[i-1]) then begin
					next_dp0 := (next_dp0 + dp0) mod PRIME;
				end;
			end;

			dp0 := next_dp0;
			dp1 := next_dp1;
		end;

		// Резултат су сви поднизови чији је збир 0 (укључујући и парне усклађене)
		// Одузимамо 1 да бисмо искључили празан подниз
		writeln((dp0 - 1 + PRIME) mod PRIME);

	end;
end.
