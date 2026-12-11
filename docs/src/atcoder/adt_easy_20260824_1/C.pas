program _C;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
var
	n, i, k, a, q, ans: int32;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);

	readln(n, k);

	ans := 0;
	q := 0;

	for i := 1 to n+1 do begin
		if i <= n then
			read(a)
		else
			a := k;

		inc(q, a);
		if q > k then begin
			inc(ans);
			q := a;
		end;
	end;
	readln;

	writeln(ans);
end.
