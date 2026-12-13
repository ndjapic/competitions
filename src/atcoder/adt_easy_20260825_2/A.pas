program _A;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
var
	k, i: int8;
	ch: char;
	s: string;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);

	readln(k);
	setlength(s, k);
	ch := 'A';

	for i := 1 to k do begin
		s[i] := ch;
		inc(ch);
	end;

	writeln(s);
end.
