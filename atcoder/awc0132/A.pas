program _A;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
var
	n, i, p, h, ans: int32;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);

	readln(n, p);

	ans := 0;
	for i := 1 to n do begin
		read(h);
		if p >= h then begin
			inc(ans);
			dec(p, h);
		end else
			inc(p, h);
	end;
	readln;

	writeln(ans);
end.
