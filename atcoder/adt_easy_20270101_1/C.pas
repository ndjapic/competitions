program _C;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
const
	NN = 50;
var
	n, m, i, j, a, b: int8;
	ans: boolean;
	s, t: array [1 .. NN] of string;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);

	readln(n, m);

	for i := 1 to n do readln(s[i]);
	for i := 1 to m do readln(t[i]);

	for a := 1 to n-m+1 do
		for b := 1 to n-m+1 do begin
			ans := true;
			for i := 1 to m do
				for j := 1 to m do
					if ans then
						ans := copy(s[a+i-1], b, m) = t[i];
			if ans then writeln(a, ' ', b);
		end;
end.
