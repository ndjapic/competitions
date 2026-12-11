program _C;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
uses
	math;
const
	NN = 500 * 1000;
var
	n, q, tp, i, j, x, x0, ans: int32;
	a: array [0 .. NN] of int32;
	c: array [0 .. NN] of int32;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);

	readln(n, q);

	for i := 1 to n do a[i] := 0;
	x0 := 0;

	for x := 1 to q do c[x] := 0;
	c[0] := n;

	ans := 0;
	for j := 1 to q do begin
		read(tp);
		case tp of

			1: begin
				read(i);
				a[i] := max(a[i], x0) + 1;
				dec(c[a[i] - 1]);
				inc(c[a[i]]);
				ans := ans xor (a[i] - 1 - x0) xor (a[i] - x0);
			end;

			2: begin
				inc(x0);
				inc(c[x0], c[x0 - 1]);
				ans := ans xor c[x0 - 1] mod 2 * ((x0 - 1) xor x0);
				c[x0 - 1] := 0;
			end;

		end;
		readln;
		writeln(ans);
	end;
end.
