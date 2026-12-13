program _B;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
uses
	generics.collections;
var
	ch: char;
	s: string;
	a: tstack<char>;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);

	readln(s);

	a := tstack<char>.create;
	for ch in s do
		if (a.count > 0) and (ch = a.peek) then
			a.pop
		else
			a.push(ch);

	writeln(a.count);
	a.free;
end.
