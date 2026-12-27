program _A;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
const
	NN = 5;
var
	notc, tci, n, i, ai, ans: int32;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);

	readln(notc);
	for tci := 1 to notc do begin

		readln(n);

		ans := -1;
		for i := 1 to n do begin
			read(ai);
			if (ai mod 3 <> 2) and ((ans = -1) or (ans > ai)) then ans := ai;
		end;
		readln;

		writeln(ans);

	end;
end.
