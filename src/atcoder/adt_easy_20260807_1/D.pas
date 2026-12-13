program _D;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
const
	NN = 100;
var
	n, m, i, j, l, x, ans: int8;
	chosen: array [1 .. NN] of boolean;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);

	readln(n, m);

	for x := 1 to m do chosen[x] := false;

	for i := 1 to n do begin
		readln(l);
		ans := 0;

		for j := 1 to l do begin
			read(x);

			if (ans = 0) and not chosen[x] then begin
				ans := x;
				chosen[x] := true;
			end;
		end;
		readln;
		writeln(ans);
	end;
end.
