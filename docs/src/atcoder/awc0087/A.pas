program _A;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
var
	t, i, x, y, ans: int32;
	a, b: string;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);

	readln(t, x, y);
	readln(a);
	readln(b);

	ans := 0;
	for i := 1 to t do begin

		case a[i] of
			'L': dec(x);
			'R': inc(x);
		end;

		case b[i] of
			'L': dec(y);
			'R': inc(y);
		end;

		if x = y then inc(ans);

	end;

	writeln(ans);
end.
