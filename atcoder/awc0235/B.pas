program _B;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
var
	n, i, c, p, t, ans: int32;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);

	readln(n, c);
	c := c * 10;

	ans := 0;
	for i := 1 to n do begin
		readln(p, t);
		case t of

			1: begin
				inc(ans);
				inc(c, p);
			end;

			2: if c >= 100-p then begin
				inc(ans);
				dec(c, 100-p);
			end;

		end;
	end;

	writeln(ans, ' ', c div 10);
end.
