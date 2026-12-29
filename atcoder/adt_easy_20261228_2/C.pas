program _C;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
const
	NN = 100;
var
	n, k, i, seats, ans: int32;
	a: array [1 .. NN] of int32;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);

	readln(n, k);

	for i := 1 to n do read(a[i]);
	readln;

	ans := 0;
	seats := 0;
	for i := 1 to n do begin
		inc(seats, a[i]);
		if seats > k then begin
			inc(ans);
			seats := a[i];
		end;
	end;

	if seats > 0 then inc(ans);
	writeln(ans);
end.
